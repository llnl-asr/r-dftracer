// SPDX-License-Identifier: MIT

#ifndef DFT_API_H
#define DFT_API_H

#ifdef DFT_HAVE_DFTRACER
#include <dftracer/dftracer.h>
#else
/* No-op stand-ins for the DFTracer C API, used when configure did not find
 * DFTracer. Regions come back NULL and every call ignores them. */
#include <stddef.h>
#include <stdint.h>
#define DF_DATA_EVENT 0
#define DF_METADATA_EVENT 1
#define DFTRACER_TRACE_TYPE_EXTERNAL 128
typedef const char* ConstEventNameType;
struct DFTracerEventType {
  const char* category;
  int layer;
  int kind;
  int aggregatable;
};
struct DFTracerData {
  void* profiler;
};
static inline void initialize_main(const char* f, const char* d, int* p) {
  (void)f;
  (void)d;
  (void)p;
}
static inline void initialize_no_bind(const char* f, const char* d, int* p) {
  (void)f;
  (void)d;
  (void)p;
}
static inline void finalize(void) {}
static inline void set_app_metadata_int(const char* k, int v) {
  (void)k;
  (void)v;
}
static inline void set_app_metadata_string(const char* k, const char* v) {
  (void)k;
  (void)v;
}
static inline void mark_used(const char* n) { (void)n; }
static inline struct DFTracerData* initialize_typed_region(
    ConstEventNameType n, const struct DFTracerEventType* t) {
  (void)n;
  (void)t;
  return NULL;
}
static inline void finalize_region(struct DFTracerData* d) { (void)d; }
static inline void update_metadata_string(struct DFTracerData* d, const char* k,
                                          const char* v) {
  (void)d;
  (void)k;
  (void)v;
}
static inline void update_metadata_int64(struct DFTracerData* d, const char* k,
                                         int64_t v) {
  (void)d;
  (void)k;
  (void)v;
}
static inline void update_metadata_double(struct DFTracerData* d, const char* k,
                                          double v) {
  (void)d;
  (void)k;
  (void)v;
}
static inline void update_metadata_append_string(struct DFTracerData* d,
                                                 const char* k, const char* s,
                                                 const char* v) {
  (void)d;
  (void)k;
  (void)s;
  (void)v;
}
static inline void update_metadata_append_int(struct DFTracerData* d,
                                              const char* k, const char* s,
                                              int64_t v) {
  (void)d;
  (void)k;
  (void)s;
  (void)v;
}
#endif

#endif
