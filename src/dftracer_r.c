// SPDX-License-Identifier: MIT

// clang-format off
// R_ext/Altrep.h needs the types from Rinternals.h.
#include <R.h>
#include <Rinternals.h>
#include <R_ext/Altrep.h>
#include <R_ext/Rdynload.h>
#include <Rversion.h>
// clang-format on
#include <pthread.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

#include "dft_api.h"

/* A DFTracer without an R layer gets R events on the first external layer. */
#ifdef DFTRACER_TRACE_TYPE_R
enum { DFT_R_LAYER = DFTRACER_TRACE_TYPE_R };
/* User layers are 128 + n, so the R layer must sit below them. */
typedef char dft_r_layer_below_external
    [DFT_R_LAYER >= 0 && DFT_R_LAYER < DFTRACER_TRACE_TYPE_EXTERNAL ? 1 : -1];
#else
enum { DFT_R_LAYER = DFTRACER_TRACE_TYPE_EXTERNAL };
#endif

#ifdef DFT_HAVE_DFTRACER
enum { DFT_AVAILABLE = 1 };
#else
enum { DFT_AVAILABLE = 0 };
#endif

/* An open region. Its handle is an external pointer whose protected slot
 * holds every R object whose strings DFTracer keeps by pointer (the name,
 * the category and each tag list), so they live until the region closes. */
typedef struct {
  struct DFTracerData* data;
  struct DFTracerEventType type;
} dft_region;

/* Open regions, innermost last. A preserved list, grown by doubling. */
static SEXP stack = NULL;
static R_xlen_t depth = 0;
/* Bumped by dft_finalize(). A dft_along vector made in an earlier session
 * opens no region, also after the package reloads and traces again. */
static int session = 0;
/* R holds a DFTracer reference. Kept here, not in R, so an interrupt between
 * the C call and the R state update cannot take or drop a second one. */
static int held = 0;
#ifndef DFTRACER_HAS_SHARED_INIT
/* R ran finalize() once. Without shared init, DFTracer cannot start again. */
static int finalized = 0;
#endif

static void region_free(SEXP h) {
  dft_region* r = (dft_region*)R_ExternalPtrAddr(h);
  if (r != NULL) {
    R_Free(r);
    R_ClearExternalPtr(h);
  }
}

/* A forked child (mclapply) inherits the parent's open regions, which are
 * not its own to close or tag. */
static R_xlen_t along_depth = 0;

static void forget_stack(void) {
  depth = 0;
  along_depth = 0;
}

/* Grows the stack before a region opens, so the push after it cannot fail
 * and leave a DFTracer region with no handle. */
static void stack_reserve(void) {
  if (stack == NULL || depth == XLENGTH(stack)) {
    R_xlen_t n = stack == NULL ? 16 : 2 * XLENGTH(stack);
    SEXP grown = PROTECT(allocVector(VECSXP, n));
    for (R_xlen_t i = 0; i < depth; i++)
      SET_VECTOR_ELT(grown, i, VECTOR_ELT(stack, i));
    R_PreserveObject(grown);
    if (stack != NULL) R_ReleaseObject(stack);
    stack = grown;
    UNPROTECT(1);
  }
}

static const char* str1(SEXP x, const char* what) {
  if (TYPEOF(x) != STRSXP || XLENGTH(x) < 1 || STRING_ELT(x, 0) == NA_STRING)
    error("%s must be one string", what);
  return CHAR(STRING_ELT(x, 0));
}

static void keep_alive(SEXP h, SEXP x) {
  SEXP prot = PROTECT(CONS(x, R_ExternalPtrProtected(h)));
  R_SetExternalPtrProtected(h, prot);
  UNPROTECT(1);
}

static void append_vector(struct DFTracerData* d, const char* key,
                          const char* sub, SEXP v) {
  R_xlen_t n = XLENGTH(v);
  switch (TYPEOF(v)) {
    case INTSXP:
      for (R_xlen_t i = 0; i < n; i++)
        update_metadata_append_int(d, key, sub, (int64_t)INTEGER(v)[i]);
      break;
    case REALSXP:
      for (R_xlen_t i = 0; i < n; i++)
        update_metadata_append_int(d, key, sub, (int64_t)REAL(v)[i]);
      break;
    case STRSXP:
      for (R_xlen_t i = 0; i < n; i++)
        update_metadata_append_string(d, key, sub, CHAR(STRING_ELT(v, i)));
      break;
    default:
      break;
  }
}

/* Tags arrive normalized by R: a named list whose values are scalars, vectors
 * of int, whole double or UTF-8 strings, or named lists of such vectors. A
 * length-1 vector marked AsIs is a one-element list tag. */
static void apply_tags(struct DFTracerData* d, SEXP tags) {
  if (d == NULL || XLENGTH(tags) == 0) return;
  SEXP names = getAttrib(tags, R_NamesSymbol);
  for (R_xlen_t i = 0; i < XLENGTH(tags); i++) {
    const char* key = CHAR(STRING_ELT(names, i));
    SEXP v = VECTOR_ELT(tags, i);
    if (TYPEOF(v) == VECSXP) {
      SEXP subs = getAttrib(v, R_NamesSymbol);
      for (R_xlen_t j = 0; j < XLENGTH(v); j++)
        append_vector(d, key, CHAR(STRING_ELT(subs, j)), VECTOR_ELT(v, j));
      continue;
    }
    if (XLENGTH(v) != 1 || inherits(v, "AsIs")) {
      append_vector(d, key, NULL, v);
      continue;
    }
    switch (TYPEOF(v)) {
      case INTSXP:
        update_metadata_int64(d, key, (int64_t)INTEGER(v)[0]);
        break;
      case REALSXP:
        update_metadata_double(d, key, REAL(v)[0]);
        break;
      case STRSXP:
        update_metadata_string(d, key, CHAR(STRING_ELT(v, 0)));
        break;
      default:
        break;
    }
  }
}

static SEXP region_open(SEXP name, SEXP cat, int layer, int kind,
                        int aggregatable, SEXP tags) {
  const char* name_s = str1(name, "name");
  const char* cat_s = str1(cat, "category");
  stack_reserve();
  dft_region* r = R_Calloc(1, dft_region);
  SEXP h = PROTECT(R_MakeExternalPtr(r, R_NilValue, R_NilValue));
  /* Not at exit: dft_finalize() runs then and must still find the region. */
  R_RegisterCFinalizerEx(h, region_free, FALSE);
  keep_alive(h, name);
  keep_alive(h, cat);
  keep_alive(h, tags);
  r->type.category = cat_s;
  r->type.layer = layer;
  r->type.kind = kind;
  r->type.aggregatable = aggregatable;
  r->data = initialize_typed_region(name_s, &r->type);
  SET_VECTOR_ELT(stack, depth++, h);
  apply_tags(r->data, tags);
  UNPROTECT(1);
  return h;
}

static int region_close(SEXP h) {
  R_xlen_t i = depth - 1;
  while (i >= 0 && VECTOR_ELT(stack, i) != h) i--;
  if (i < 0) return 0;
  dft_region* r = (dft_region*)R_ExternalPtrAddr(h);
  if (r != NULL && r->data != NULL) {
    finalize_region(r->data);
    r->data = NULL;
  }
  for (; i < depth - 1; i++) SET_VECTOR_ELT(stack, i, VECTOR_ELT(stack, i + 1));
  SET_VECTOR_ELT(stack, --depth, R_NilValue);
  R_SetExternalPtrProtected(h, R_NilValue);
  return 1;
}

static void close_all(void) {
  while (depth > 0) region_close(VECTOR_ELT(stack, depth - 1));
}

static const char* opt_string(SEXP x) {
  return isNull(x) ? NULL : str1(x, "option");
}

SEXP dft_c_available(void) { return ScalarLogical(DFT_AVAILABLE); }

SEXP dft_c_r_layer(void) { return ScalarInteger(DFT_R_LAYER); }

/* With shared init, an init after another library's last finalize takes no
 * reference and DFTracer stays off. */
static int took_reference(void) {
#ifdef DFTRACER_HAS_SHARED_INIT
  return dftracer_is_active();
#else
  return 1;
#endif
}

SEXP dft_c_initialize(SEXP log_file, SEXP data_dirs, SEXP process_id,
                      SEXP bind) {
  if (held) return ScalarLogical(1);
#ifndef DFTRACER_HAS_SHARED_INIT
  if (finalized) return ScalarLogical(0);
#endif
  int pid = isNull(process_id) ? -1 : asInteger(process_id);
  int* pid_ptr = isNull(process_id) ? NULL : &pid;
  if (asLogical(bind))
    initialize_main(opt_string(log_file), opt_string(data_dirs), pid_ptr);
  else
    initialize_no_bind(opt_string(log_file), opt_string(data_dirs), pid_ptr);
  held = took_reference();
  return ScalarLogical(held);
}

/* TRUE when another library in this process already started DFTracer. */
SEXP dft_c_active(void) {
#if defined(DFT_HAVE_DFTRACER) && defined(DFTRACER_HAS_SHARED_INIT)
  return ScalarLogical(!held && dftracer_is_active());
#else
  return ScalarLogical(0);
#endif
}

SEXP dft_c_can_join(void) {
#if defined(DFT_HAVE_DFTRACER) && defined(DFTRACER_HAS_SHARED_INIT)
  return ScalarLogical(1);
#else
  return ScalarLogical(0);
#endif
}

/* Joins a DFTracer that another library in this process started. R takes its
 * own reference, so that library's last finalize cannot stop tracing while R
 * records. */
SEXP dft_c_join(void) {
#ifdef DFTRACER_HAS_SHARED_INIT
  if (!held && dftracer_is_active()) {
    initialize_main(NULL, NULL, NULL);
    held = took_reference();
  }
  return ScalarLogical(held);
#else
  return ScalarLogical(0);
#endif
}

SEXP dft_c_finalize(SEXP fini) {
  close_all();
  session++;
  if (asLogical(fini) && held) {
    finalize();
#ifndef DFTRACER_HAS_SHARED_INIT
    finalized = 1;
#endif
  }
  held = 0;
  return R_NilValue;
}

SEXP dft_c_region_open(SEXP name, SEXP cat, SEXP layer, SEXP kind,
                       SEXP aggregatable, SEXP tags) {
  return region_open(name, cat, asInteger(layer), asInteger(kind),
                     asLogical(aggregatable), tags);
}

SEXP dft_c_region_close(SEXP h) { return ScalarLogical(region_close(h)); }

SEXP dft_c_region_tag(SEXP tags) {
  if (depth == 0) return ScalarLogical(0);
  SEXP h = VECTOR_ELT(stack, depth - 1);
  keep_alive(h, tags);
  dft_region* r = (dft_region*)R_ExternalPtrAddr(h);
  apply_tags(r->data, tags);
  return ScalarLogical(1);
}

/* v, or NULL when reading its elements could run code. A forced promise can
 * hold the missing arg. An ALTREP element runs its class code, such as a
 * dft_along pass. */
SEXP dft_c_plain(SEXP v) {
  return v == R_MissingArg || ALTREP(v) ? R_NilValue : v;
}

/* The value bound to sym in the frame env, or NULL when reading it could run
 * code: a promise not yet forced or an active binding. */
SEXP dft_c_peek(SEXP sym, SEXP env) {
  if (TYPEOF(sym) != SYMSXP || TYPEOF(env) != ENVSXP) return R_NilValue;
#if R_VERSION >= R_Version(4, 6, 0)
  R_BindingType_t t = R_GetBindingType(sym, env);
  if (t != R_BindingTypeValue && t != R_BindingTypeForced) return R_NilValue;
  SEXP v = R_getVar(sym, env, FALSE);
#else
#if R_VERSION >= R_Version(4, 2, 0)
  if (!R_existsVarInFrame(env, sym)) return R_NilValue;
#endif
  /* Before R 4.2 the caller checks with exists() that sym is bound in env.
   * Before R 4.6 a forced promise looks like any other, so all are skipped. */
  if (R_BindingIsActive(sym, env)) return R_NilValue;
  SEXP v = Rf_findVarInFrame(env, sym);
  if (TYPEOF(v) == PROMSXP) return R_NilValue;
#endif
  return dft_c_plain(v);
}

SEXP dft_c_app_metadata(SEXP key, SEXP value) {
  const char* k = str1(key, "key");
  if (TYPEOF(value) == STRSXP) {
    set_app_metadata_string(k, str1(value, "value"));
  } else if (TYPEOF(value) == REALSXP) {
    if (XLENGTH(value) != 1) error("`value` must be one double");
/* The R layer and the double setter came in the same DFTracer change. */
#ifdef DFTRACER_TRACE_TYPE_R
    set_app_metadata_double(k, REAL(value)[0]);
#else
    char buf[32];
    snprintf(buf, sizeof buf, "%.15g", REAL(value)[0]);
    set_app_metadata_string(k, buf);
#endif
  } else {
    set_app_metadata_int(k, asInteger(value));
  }
  return R_NilValue;
}

SEXP dft_c_mark_used(SEXP name) {
  mark_used(str1(name, "name"));
  return R_NilValue;
}

/* dft_along: an integer vector 1..n whose element reads open a region per
 * pass. data1 is a list (state in a raw vector, so no finalizer, then name,
 * cat, tags, step key, open region handle). data2 is a plain copy, made only
 * when R asks for the whole vector; once made, it holds the values. */
typedef struct {
  R_xlen_t n;
  R_xlen_t cur;
  int layer;
  int kind;
  int aggregatable;
  int done;   /* no pass open; a new loop from element 0 starts again */
  int closed; /* .local_envir exited; reads only return values */
  int session;
} dft_along_state;

enum {
  ALONG_STATE,
  ALONG_NAME,
  ALONG_CAT,
  ALONG_TAGS,
  ALONG_STEP,
  ALONG_OPEN,
  ALONG_SLOTS
};

static R_altrep_class_t along_class;

static SEXP along_slots(SEXP x) { return R_altrep_data1(x); }

static dft_along_state* along_state(SEXP x) {
  return (dft_along_state*)RAW(VECTOR_ELT(along_slots(x), ALONG_STATE));
}

static void along_close_open(SEXP x) {
  SEXP slots = along_slots(x);
  SEXP h = VECTOR_ELT(slots, ALONG_OPEN);
  if (!isNull(h)) {
    region_close(h);
    SET_VECTOR_ELT(slots, ALONG_OPEN, R_NilValue);
  }
}

/* Live loops, outermost first. A loop's pass holds every loop made after it,
 * so a new pass of an outer loop ends the inner loops of the last pass. */
static SEXP along_stack = NULL;

static void along_finish(SEXP x) {
  along_close_open(x);
  along_state(x)->done = 1;
}

static R_xlen_t along_find(SEXP x) {
  R_xlen_t k = along_depth - 1;
  while (k >= 0 && VECTOR_ELT(along_stack, k) != x) k--;
  return k;
}

/* Finishes the loops at index k and above. */
static void along_unwind(R_xlen_t k) {
  while (along_depth > k) {
    along_finish(VECTOR_ELT(along_stack, along_depth - 1));
    SET_VECTOR_ELT(along_stack, --along_depth, R_NilValue);
  }
}

static void along_push(SEXP x) {
  if (along_stack == NULL || along_depth == XLENGTH(along_stack)) {
    R_xlen_t n = along_stack == NULL ? 8 : 2 * XLENGTH(along_stack);
    SEXP grown = PROTECT(allocVector(VECSXP, n));
    for (R_xlen_t i = 0; i < along_depth; i++)
      SET_VECTOR_ELT(grown, i, VECTOR_ELT(along_stack, i));
    R_PreserveObject(grown);
    if (along_stack != NULL) R_ReleaseObject(along_stack);
    along_stack = grown;
    UNPROTECT(1);
  }
  SET_VECTOR_ELT(along_stack, along_depth++, x);
}

static R_xlen_t along_length(SEXP x) { return along_state(x)->n; }

/* Element i: from data2 when R made it (it may have been modified). */
static int along_value(SEXP x, R_xlen_t i) {
  SEXP v = R_altrep_data2(x);
  return isNull(v) ? (int)(i + 1) : INTEGER(v)[i];
}

static int along_elt(SEXP x, R_xlen_t i) {
  dft_along_state* st = along_state(x);
  if (st->session != session || st->closed) return along_value(x, i);
  /* A new loop over a finished vector, such as an inner vector made once
   * outside its outer loop, starts again at element 0. */
  if (st->done && i == 0) {
    st->done = 0;
    st->cur = -1;
  }
  if (st->done || i == st->cur) return along_value(x, i);
  /* A loop joins the stack on its first read, not when it is made, so a
   * vector made early does not end up inside a loop that runs before it. */
  R_xlen_t k = along_find(x);
  if (k >= 0)
    along_unwind(k + 1);
  else
    along_push(x);
  along_close_open(x);
  SEXP slots = along_slots(x);
  SEXP h = PROTECT(region_open(
      VECTOR_ELT(slots, ALONG_NAME), VECTOR_ELT(slots, ALONG_CAT), st->layer,
      st->kind, st->aggregatable, VECTOR_ELT(slots, ALONG_TAGS)));
  SET_VECTOR_ELT(slots, ALONG_OPEN, h);
  st->cur = i;
  SEXP step = VECTOR_ELT(slots, ALONG_STEP);
  keep_alive(h, step);
  dft_region* r = (dft_region*)R_ExternalPtrAddr(h);
  if (r->data != NULL)
    update_metadata_int64(r->data, CHAR(STRING_ELT(step, 0)), (int64_t)(i + 1));
  UNPROTECT(1);
  return along_value(x, i);
}

static SEXP along_plain(SEXP x) {
  SEXP v = R_altrep_data2(x);
  if (isNull(v)) {
    R_xlen_t n = along_state(x)->n;
    v = PROTECT(allocVector(INTSXP, n));
    int* p = INTEGER(v);
    for (R_xlen_t i = 0; i < n; i++) p[i] = (int)(i + 1);
    R_set_altrep_data2(x, v);
    UNPROTECT(1);
  }
  return v;
}

static void* along_dataptr(SEXP x, Rboolean writeable) {
  (void)writeable;
  return INTEGER(along_plain(x));
}

static const void* along_dataptr_or_null(SEXP x) {
  SEXP v = R_altrep_data2(x);
  return isNull(v) ? NULL : INTEGER(v);
}

/* Subsets and copies read the plain values, so x[1:2], head(x) or str(x)
 * open no region. */
static SEXP along_extract_subset(SEXP x, SEXP indx, SEXP call) {
  (void)call;
  /* Positive indices need no copy of the whole sequence; past n they give
   * NA. Base R handles the rest: R 4.7 rejects a finite index above 2^52. */
  if (isNull(R_altrep_data2(x)) &&
      (TYPEOF(indx) == INTSXP || TYPEOF(indx) == REALSXP)) {
    R_xlen_t n = along_state(x)->n, m = XLENGTH(indx);
    int ok = 1;
    for (R_xlen_t j = 0; j < m && ok; j++) {
      double v = TYPEOF(indx) == INTSXP
                     ? (INTEGER(indx)[j] == NA_INTEGER ? -1 : INTEGER(indx)[j])
                     : REAL(indx)[j];
      ok = v >= 1 && (v <= 4503599627370496.0 || v == R_PosInf);
    }
    if (ok) {
      SEXP v = PROTECT(allocVector(INTSXP, m));
      int* out = INTEGER(v);
      for (R_xlen_t j = 0; j < m; j++) {
        double i = TYPEOF(indx) == INTSXP ? INTEGER(indx)[j] : REAL(indx)[j];
        out[j] = i < (double)n + 1 ? (int)i : NA_INTEGER;
      }
      UNPROTECT(1);
      return v;
    }
  }
  /* eval() would run a symbol or call index as code; R's default rejects it. */
  if (TYPEOF(indx) != LGLSXP && TYPEOF(indx) != INTSXP &&
      TYPEOF(indx) != REALSXP && TYPEOF(indx) != STRSXP)
    return NULL;
  SEXP e = PROTECT(lang3(R_BracketSymbol, along_plain(x), indx));
  SEXP v = eval(e, R_BaseEnv);
  UNPROTECT(1);
  return v;
}

static SEXP along_duplicate(SEXP x, Rboolean deep) {
  (void)deep;
  return duplicate(along_plain(x));
}

static R_xlen_t along_get_region(SEXP x, R_xlen_t i, R_xlen_t n, int* buf) {
  R_xlen_t len = along_state(x)->n;
  R_xlen_t k = 0;
  for (; k < n && i + k < len; k++) buf[k] = along_value(x, i + k);
  return k;
}

SEXP dft_c_along(SEXP n, SEXP name, SEXP cat, SEXP layer, SEXP kind,
                 SEXP aggregatable, SEXP tags, SEXP step) {
  str1(name, "name");
  str1(cat, "category");
  str1(step, "step");
  SEXP slots = PROTECT(allocVector(VECSXP, ALONG_SLOTS));
  SEXP raw = allocVector(RAWSXP, sizeof(dft_along_state));
  SET_VECTOR_ELT(slots, ALONG_STATE, raw);
  dft_along_state* st = (dft_along_state*)RAW(raw);
  memset(st, 0, sizeof(*st));
  st->n = (R_xlen_t)asReal(n);
  st->cur = -1;
  st->layer = asInteger(layer);
  st->kind = asInteger(kind);
  st->aggregatable = asLogical(aggregatable);
  st->session = session;
  SET_VECTOR_ELT(slots, ALONG_NAME, name);
  SET_VECTOR_ELT(slots, ALONG_CAT, cat);
  SET_VECTOR_ELT(slots, ALONG_TAGS, tags);
  SET_VECTOR_ELT(slots, ALONG_STEP, step);
  SEXP x = R_new_altrep(along_class, slots, R_NilValue);
  UNPROTECT(1);
  return x;
}

SEXP dft_c_along_close(SEXP x) {
  if (!ALTREP(x) || !R_altrep_inherits(x, along_class)) return R_NilValue;
  R_xlen_t k = along_find(x);
  if (k >= 0)
    along_unwind(k);
  else
    along_finish(x);
  along_state(x)->closed = 1;
  return R_NilValue;
}

SEXP dft_c_along_close_all(void) {
  along_unwind(0);
  return R_NilValue;
}

static const R_CallMethodDef call_entries[] = {
    {"dft_c_available", (DL_FUNC)&dft_c_available, 0},
    {"dft_c_r_layer", (DL_FUNC)&dft_c_r_layer, 0},
    {"dft_c_initialize", (DL_FUNC)&dft_c_initialize, 4},
    {"dft_c_active", (DL_FUNC)&dft_c_active, 0},
    {"dft_c_can_join", (DL_FUNC)&dft_c_can_join, 0},
    {"dft_c_join", (DL_FUNC)&dft_c_join, 0},
    {"dft_c_finalize", (DL_FUNC)&dft_c_finalize, 1},
    {"dft_c_region_open", (DL_FUNC)&dft_c_region_open, 6},
    {"dft_c_region_close", (DL_FUNC)&dft_c_region_close, 1},
    {"dft_c_region_tag", (DL_FUNC)&dft_c_region_tag, 1},
    {"dft_c_peek", (DL_FUNC)&dft_c_peek, 2},
    {"dft_c_plain", (DL_FUNC)&dft_c_plain, 1},
    {"dft_c_app_metadata", (DL_FUNC)&dft_c_app_metadata, 2},
    {"dft_c_mark_used", (DL_FUNC)&dft_c_mark_used, 1},
    {"dft_c_along", (DL_FUNC)&dft_c_along, 8},
    {"dft_c_along_close", (DL_FUNC)&dft_c_along_close, 1},
    {"dft_c_along_close_all", (DL_FUNC)&dft_c_along_close_all, 0},
    {NULL, NULL, 0}};

void R_init_dftracer(DllInfo* dll) {
  R_registerRoutines(dll, NULL, call_entries, NULL, NULL);
  R_useDynamicSymbols(dll, FALSE);
  R_forceSymbols(dll, TRUE);
  along_class = R_make_altinteger_class("dft_along", "dftracer", dll);
  R_set_altrep_Length_method(along_class, along_length);
  R_set_altvec_Dataptr_method(along_class, along_dataptr);
  R_set_altvec_Dataptr_or_null_method(along_class, along_dataptr_or_null);
  R_set_altinteger_Elt_method(along_class, along_elt);
  R_set_altinteger_Get_region_method(along_class, along_get_region);
  R_set_altvec_Extract_subset_method(along_class, along_extract_subset);
  R_set_altrep_Duplicate_method(along_class, along_duplicate);
  pthread_atfork(NULL, NULL, forget_stack);
}
