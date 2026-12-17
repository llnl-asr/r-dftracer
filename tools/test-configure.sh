#!/bin/sh
# SPDX-License-Identifier: MIT
#
# Tests the shell functions of configure that prepare a DFTracer source
# build: each library layout is slimmed, copied as R copies it (links become
# files) and loaded from the copy. Needs Linux, gcc, readelf, ldd, patchelf and git.
#
#   sh tools/test-configure.sh [path/to/configure]
cfg=$(cd "$(dirname "${1:-configure}")" && pwd)/$(basename "${1:-configure}")
TT=$(mktemp -d)
trap 'rm -rf "$TT"' EXIT
sed -n -e '/^\(export \)\{0,1\}LC_ALL=/p' -e '/^export LC_ALL$/p' -e '/^shq() {/p' -e '/^find_libdir() {/,/^}/p' -e '/^origin_path() {/,/^}/p' \
  -e '/^slim_libdir() (/,/^)/p' -e '/^slim_prefix() {/,/^}/p' \
  -e '/^check_copy() {/,/^}/p' -e '/^make_cmake_home() {/,/^}/p' \
  -e '/^run_cmake() {/p' -e '/^pc_safe() {/,/^}/p' "$cfg" > "$TT/fns.sh"
# try_flags holds a here-document with its own closing brace.
sed -n '/^try_flags() {/,/^  return 1$/p' "$cfg" >> "$TT/fns.sh"
echo '}' >> "$TT/fns.sh"
. "$TT/fns.sh"

fails=0
is() { # name got want
  if [ "$2" = "$3" ]; then
    echo "ok   $1"
  else
    echo "FAIL $1: got [$2] want [$3]"
    fails=$((fails + 1))
  fi
}
lib() { # file soname code [gcc args]
  n=$1; so=$2; c=$3; shift 3
  printf '%s\n' "$c" > "$TT/src.c"
  gcc -shared -fPIC -Wl,-soname,"$so" -o "$n" "$TT/src.c" "$@"
}
run() { # prefix core-folder want name
  rm -rf "$TT/copy"
  cp -RL "$1" "$TT/copy"
  printf 'int c(void); int main(void){return c();}\n' > "$TT/m.c"
  gcc -o "$TT/m" "$TT/m.c" "$TT/copy/$2/libdftracer_core.so.3" -Wl,-rpath,"$TT/copy/$2" \
    -Wl,--allow-shlib-undefined 2>/dev/null
  "$TT/m"
  is "$4 loads from the copy" "$?" "$3"
}
slim() { slim_prefix "$1"; is "$2 slim" "$?" 0; }
cc_rc() { check_copy "$1" >/dev/null 2>&1; echo $?; }
ls1() { ls "$1" | tr '\n' ' '; }

# A: lib64 dependency with RPATH and links, deps/lib, dead and outside paths.
p="$TT/pre fix\\n"
mkdir -p "$p/lib" "$p/lib64" "$p/deps/lib" "$p/bin" "$p/include/dftracer" "$p/include/boost"
lib "$p/lib64/libuv.so.1.0.0" libuv.so.1 'int u(void){return 1;}' -Wl,--disable-new-dtags,-rpath,"$p/lib64"
ln -s libuv.so.1.0.0 "$p/lib64/libuv.so.1"; ln -s libuv.so.1 "$p/lib64/libuv.so"
lib "$p/deps/lib/libw.so.1" libw.so.1 'int w(void){return 2;}'
lib "$p/lib/libdftracer_core.so.3.0" libdftracer_core.so.3 'int u(void); int w(void); int c(void){return u() + w();}' \
  -Wl,-rpath,"/opt/sys/lib:$p/lib:/opt/gcc/lib64:$p/lib64/:\$ORIGIN/../x:$p//deps/lib/:$p/bin:/opt/gcc/lib64" \
  "$p/lib64/libuv.so.1.0.0" "$p/deps/lib/libw.so.1"
ln -s libdftracer_core.so.3.0 "$p/lib/libdftracer_core.so.3"
slim "$p" A
run "$p" lib 3 A

# B: lib64 is a link to lib.
q="$TT/q"; mkdir -p "$q/lib" "$q/include/dftracer"; ln -s lib "$q/lib64"
lib "$q/lib/libv.so.1" libv.so.1 'int v(void){return 4;}'
lib "$q/lib/libdftracer_core.so.3" libdftracer_core.so.3 'int v(void); int c(void){return v();}' \
  -Wl,-rpath,"$q/lib64" "$q/lib/libv.so.1"
slim "$q" B
is "B top" "$(ls1 "$q")" "include lib lib64 "
run "$q" lib 4 B
is "B check_copy" "$(cc_rc "$q")" 0

# C: the current libx in lib, an older build with the same SONAME in lib64.
r="$TT/r"; mkdir -p "$r/lib" "$r/lib64" "$r/include/dftracer"
lib "$r/lib/libx.so.1.2.3" libx.so.1 'int x(void){return 22;}'
ln -s libx.so.1.2.3 "$r/lib/libx.so.1"; ln -s libx.so.1 "$r/lib/libx.so"
lib "$r/lib64/libx.so.1" libx.so.1 'int x(void){return 11;}'
ln -s ../lib/libx.so "$r/lib64/libx.so"
lib "$r/lib/libdftracer_core.so.3" libdftracer_core.so.3 'int x(void); int c(void){return x();}' \
  -Wl,-rpath,"$r/lib:$r/lib64" "$r/lib/libx.so.1.2.3"
slim "$r" C
is "C lib" "$(ls1 "$r/lib")" "libdftracer_core.so.3 libx.so.1 "
is "C lib64" "$(ls1 "$r/lib64")" "libx.so libx.so.1 "
run "$r" lib 22 C

# D: same file name in lib and lib64, different SONAMEs, the core needs both.
s="$TT/s"; mkdir -p "$s/lib" "$s/lib64" "$s/include/dftracer"
lib "$s/lib/libx.so.2" libx9.so 'int a(void){return 5;}'
lib "$s/lib64/libx.so.2" libx.so.2 'int b(void){return 6;}'
lib "$s/lib/libdftracer_core.so.3" libdftracer_core.so.3 'int a(void); int b(void); int c(void){return a() + b();}' \
  -Wl,-rpath,"$s/lib:$s/lib64" "$s/lib/libx.so.2" "$s/lib64/libx.so.2"
slim "$s" D
is "D lib" "$(ls1 "$s/lib")" "libdftracer_core.so.3 libx9.so "
run "$s" lib 11 D

# E: a library with no SONAME, loaded by its link name.
e="$TT/e"; mkdir -p "$e/lib" "$e/include/dftracer"
printf 'int bar(void){return 7;}\n' > "$TT/bar.c"
gcc -shared -fPIC -o "$e/lib/libbar.so.1" "$TT/bar.c"
ln -s libbar.so.1 "$e/lib/libbar.so"
lib "$e/lib/libdftracer_core.so.3" libdftracer_core.so.3 'int bar(void); int c(void){return bar();}' \
  -Wl,-rpath,"$e/lib" -L"$e/lib" -lbar
slim "$e" E
is "E lib" "$(ls1 "$e/lib")" "libbar.so libbar.so.1 libdftracer_core.so.3 "
run "$e" lib 7 E

# F: the prefix given through a link; RUNPATH names the physical path.
mkdir -p "$TT/f-real/lib" "$TT/f-real/lib64" "$TT/f-real/include/dftracer"
ln -s f-real "$TT/f"
lib "$TT/f-real/lib64/libg.so.1" libg.so.1 'int g(void){return 8;}'
lib "$TT/f-real/lib/libdftracer_core.so.3" libdftracer_core.so.3 'int g(void); int c(void){return g();}' \
  -Wl,-rpath,"$TT/f-real/lib64" "$TT/f-real/lib64/libg.so.1"
slim "$TT/f" F
run "$TT/f-real" lib 8 F

# G: lib is a link to deps/lib, which holds the core.
g="$TT/g"; mkdir -p "$g/deps/lib" "$g/include/dftracer"; ln -s deps/lib "$g/lib"
lib "$g/deps/lib/libh.so.1" libh.so.1 'int h(void){return 9;}'
lib "$g/deps/lib/libdftracer_core.so.3.1" libdftracer_core.so.3 'int h(void); int c(void){return h();}' \
  -Wl,-rpath,"$g/lib" "$g/deps/lib/libh.so.1"
ln -s libh.so.1 "$g/deps/lib/libh.so"
slim "$g" G
is "G libdir" "$(find_libdir "$g")" "$g/lib"
run "$g" lib 9 G

# H: an entry that leaves the prefix through .. stays absolute.
h="$TT/h"; mkdir -p "$h/lib" "$h/include/dftracer" "$TT/outside"
lib "$TT/outside/libo.so.1" libo.so.1 'int o(void){return 10;}'
lib "$h/lib/libdftracer_core.so.3" libdftracer_core.so.3 'int o(void); int c(void){return o();}' \
  -Wl,-rpath,"$h/lib/../../outside" "$TT/outside/libo.so.1"
slim "$h" H
run "$h" lib 10 H
is "H check_copy" "$(cc_rc "$h")" 0

# Dead prefix path: the check fails and leaves the tree in place.
k="$TT/k"; mkdir -p "$k/lib" "$k/lib64" "$k/include/dftracer"
lib "$k/lib64/libk.so.1" libk.so.1 'int k(void){return 1;}'
lib "$k/lib/libdftracer_core.so.3" libdftracer_core.so.3 'int k(void); int c(void){return k();}' \
  -Wl,-rpath,"$k/lib64" "$k/lib64/libk.so.1"
is "dead path check_copy" "$(cc_rc "$k")" 1
is "dead path tree kept" "$(ls1 "$k")" "include lib lib64 "

# I: lib64 -> lib, and an $ORIGIN entry through the link.
i="$TT/i"; mkdir -p "$i/lib/deep" "$i/include/dftracer"; ln -s lib "$i/lib64"
lib "$i/lib/deep/libdeep.so.1" libdeep.so.1 'int dp(void){return 12;}'
lib "$i/lib/libdftracer_core.so.3" libdftracer_core.so.3 'int dp(void); int c(void){return dp();}' \
  -Wl,-rpath,'$ORIGIN/../lib64/deep' "$i/lib/deep/libdeep.so.1"
slim "$i" I
run "$i" lib 12 I

# J: a file link to the only copy of a library in another folder.
j="$TT/j"; mkdir -p "$j/lib" "$j/lib64" "$j/include/dftracer"
lib "$j/lib64/libdep.so.1.0" libdep.so.1 'int dep(void){return 13;}'
ln -s ../lib64/libdep.so.1.0 "$j/lib/libdep.so.1"
lib "$j/lib/libdftracer_core.so.3" libdftracer_core.so.3 'int dep(void); int c(void){return dep();}' \
  -Wl,-rpath,'$ORIGIN' "$j/lib64/libdep.so.1.0"
slim "$j" J
is "J lib" "$(ls1 "$j/lib")" "libdep.so.1 libdftracer_core.so.3 "
run "$j" lib 13 J

# K: a library outside the named folders with a prefix RUNPATH.
k2="$TT/k2"; mkdir -p "$k2/lib" "$k2/lib64" "$k2/deps/lib" "$k2/include/dftracer"
lib "$k2/lib64/libend.so.1" libend.so.1 'int en(void){return 14;}'
lib "$k2/deps/lib/libmiddle.so.1" libmiddle.so.1 'int en(void); int mid(void){return en();}' \
  -Wl,-rpath,"$k2/lib64" "$k2/lib64/libend.so.1"
lib "$k2/lib/libdftracer_core.so.3" libdftracer_core.so.3 'int mid(void); int c(void){return mid();}' \
  -Wl,-rpath,"$k2/deps/lib" "$k2/deps/lib/libmiddle.so.1"
slim "$k2" K
run "$k2" lib 14 K
is "K check_copy" "$(cc_rc "$k2")" 0

is "origin_path" "$(origin_path /tmp/p/1/lib /tmp/p/01/lib)" '$ORIGIN/../../01/lib'

# M: a folder link inside lib, searched as $ORIGIN/bridge.
mm="$TT/mm"; mkdir -p "$mm/lib" "$mm/deps/lib" "$mm/include/dftracer"; ln -s ../deps/lib "$mm/lib/bridge"
lib "$mm/deps/lib/libbr.so.1" libbr.so.1 'int br(void){return 15;}'
lib "$mm/lib/libdftracer_core.so.3" libdftracer_core.so.3 'int br(void); int c(void){return br();}' \
  -Wl,-rpath,'$ORIGIN/bridge' "$mm/deps/lib/libbr.so.1"
slim "$mm" M
is "M lib" "$(ls1 "$mm/lib")" "bridge libdftracer_core.so.3 "
run "$mm" lib 15 M

# N: an alias link into another folder becomes a copy, then its SONAME.
nn="$TT/nn"; mkdir -p "$nn/lib" "$nn/lib64" "$nn/include/dftracer"
lib "$nn/lib64/libreal.so.1" libreal.so.1 'int re(void){return 16;}'
ln -s ../lib64/libreal.so.1 "$nn/lib/libalias.so"
lib "$nn/lib/libdftracer_core.so.3" libdftracer_core.so.3 'int c(void){return 16;}'
slim "$nn" N
is "N lib" "$(ls1 "$nn/lib")" "libdftracer_core.so.3 libreal.so.1 "

# X: an unslimmed tree with a textual prefix path fails the check.
x="$TT/x"; mkdir -p "$x/lib" "$x/include/dftracer" "$TT/ext"
lib "$TT/ext/libe.so.1" libe.so.1 'int ee(void){return 1;}'
lib "$x/lib/libdftracer_core.so.3" libdftracer_core.so.3 'int ee(void); int c(void){return ee();}' \
  -Wl,-rpath,"$x/lib/../../ext" "$TT/ext/libe.so.1"
is "X check_copy" "$(cc_rc "$x")" 1

# P: an absolute DT_NEEDED into the build tree fails the check.
pp="$TT/pp"; mkdir -p "$pp/lib" "$pp/include/dftracer"
printf 'int bb(void){return 1;}\n' > "$TT/bb.c"
gcc -shared -fPIC -o "$pp/lib/libb.so.1" "$TT/bb.c"
lib "$pp/lib/libdftracer_core.so.3" libdftracer_core.so.3 'int bb(void); int c(void){return bb();}' "$pp/lib/libb.so.1"
slim "$pp" P
is "P check_copy" "$(cc_rc "$pp")" 1

# Q: a link to a library outside the prefix is not copied in.
qq="$TT/qq"; mkdir -p "$qq/lib" "$qq/include/dftracer" "$TT/sys"
lib "$TT/sys/libsys.so.1" libsys.so.1 'int sy(void){return 1;}'
ln -s "$TT/sys/libsys.so.1" "$qq/lib/libsys.so"
printf 'int zz(void){return 1;}\n' > "$TT/zz.c"
gcc -shared -fPIC -o "$TT/sys/libnos.so.1" "$TT/zz.c"
ln -s "$TT/sys/libnos.so.1" "$qq/lib/libnos.so"
lib "$qq/lib/libdftracer_core.so.3" libdftracer_core.so.3 'int c(void){return 1;}'
slim "$qq" Q
is "Q lib" "$(ls1 "$qq/lib")" "libdftracer_core.so.3 "

# R: an absolute DT_NEEDED through a link to the build tree fails the check.
rr="$TT/rr"; mkdir -p "$rr/lib" "$rr/include/dftracer"; ln -s "$rr/lib" "$TT/lnk"
gcc -shared -fPIC -o "$rr/lib/libb.so.1" "$TT/bb.c"
lib "$rr/lib/libdftracer_core.so.3" libdftracer_core.so.3 'int bb(void); int c(void){return bb();}' "$TT/lnk/libb.so.1"
is "R check_copy" "$(cc_rc "$rr")" 1

# T: the same through a link whose name has a space.
uu="$TT/uu"; mkdir -p "$uu/lib" "$uu/include/dftracer"; ln -s "$uu/lib" "$TT/l nk"
gcc -shared -fPIC -o "$uu/lib/libb.so.1" "$TT/bb.c"
lib "$uu/lib/libdftracer_core.so.3" libdftracer_core.so.3 'int bb(void); int c(void){return bb();}' "$TT/l nk/libb.so.1"
is "T check_copy" "$(cc_rc "$uu")" 1

# V: a relative DT_NEEDED that resolves from the current folder.
vv="$TT/vv"; mkdir -p "$vv/lib" "$vv/include/dftracer"
gcc -shared -fPIC -o "$vv/lib/libbar.so" "$TT/bb.c"
(cd "$TT" && lib "$vv/lib/libdftracer_core.so.3" libdftracer_core.so.3 'int bb(void); int c(void){return bb();}' vv/lib/libbar.so)
is "V check_copy" "$(cd "$TT" && cc_rc "$vv")" 1

# W: a dependency with no search path needs a library next to it.
w="$TT/w"; mkdir -p "$w/lib" "$w/include/dftracer"
lib "$w/lib/libb2.so.1" libb2.so.1 'int b2(void){return 16;}'
lib "$w/lib/liba2.so.1" liba2.so.1 'int b2(void); int a2(void){return b2();}' "$w/lib/libb2.so.1"
lib "$w/lib/libdftracer_core.so.3" libdftracer_core.so.3 'int a2(void); int c(void){return a2();}' \
  -Wl,-rpath,"$w/lib" "$w/lib/liba2.so.1"
slim "$w" W
is "W check_copy" "$(cc_rc "$w")" 0
run "$w" lib 16 W

# W2: the core has $ORIGIN as DT_RPATH and the middle library has no search path.
w2="$TT/w2"; mkdir -p "$w2/lib" "$w2/include/dftracer"
lib "$w2/lib/libb3.so.1" libb3.so.1 'int b3(void){return 20;}'
lib "$w2/lib/liba3.so.1" liba3.so.1 'int b3(void); int a3(void){return b3();}' "$w2/lib/libb3.so.1"
lib "$w2/lib/libdftracer_core.so.3" libdftracer_core.so.3 'int a3(void); int c(void){return a3();}' \
  -Wl,--disable-new-dtags,-rpath,'$ORIGIN' "$w2/lib/liba3.so.1"
slim "$w2" W2
is "W2 check_copy" "$(cc_rc "$w2")" 0
run "$w2" lib 20 W2

# Y: a linker script named like a library.
y="$TT/y"; mkdir -p "$y/lib" "$y/include/dftracer"
lib "$y/lib/libdftracer_core.so.3" libdftracer_core.so.3 'int c(void){return 17;}'
printf 'INPUT(libdftracer_core.so.3)\n' > "$y/lib/libfoo.so"
slim "$y" Y
is "Y lib" "$(ls1 "$y/lib")" "libdftracer_core.so.3 libfoo.so "
run "$y" lib 17 Y

# Z: a relative search path that resolves from the current folder.
z="$TT/z"; mkdir -p "$z/lib" "$z/include/dftracer"
lib "$z/lib/libdftracer_core.so.3" libdftracer_core.so.3 'int c(void){return 1;}' -Wl,-rpath,../deps
is "Z check_copy" "$(cc_rc "$z")" 1

# S: another multi-arch folder.
ss="$TT/ss"; mkdir -p "$ss/lib/powerpc64le-linux-gnu"
lib "$ss/lib/powerpc64le-linux-gnu/libdftracer_core.so.3" libdftracer_core.so.3 'int c(void){return 1;}'
is "S find_libdir" "$(find_libdir "$ss")" "$ss/lib/powerpc64le-linux-gnu"

# L1: a bundled library in lib64 that the core finds only through LD_LIBRARY_PATH.
l1="$TT/l1"; mkdir -p "$l1/lib" "$l1/lib64" "$l1/include/dftracer" "$TT/l1env"
lib "$l1/lib64/libq.so.1" libq.so.1 'int q(void){return 18;}'
cp "$l1/lib64/libq.so.1" "$TT/l1env/"
lib "$l1/lib/libdftracer_core.so.3" libdftracer_core.so.3 'int q(void); int c(void){return q();}' \
  -Wl,-rpath,"$l1/lib" "$l1/lib64/libq.so.1"
slim "$l1" L1
is "L1 check_copy with LD_LIBRARY_PATH" "$(LD_LIBRARY_PATH="$TT/l1env" cc_rc "$l1")" 1

# L2: a bundled library that an HPC module also gives through LD_LIBRARY_PATH.
l2="$TT/l2"; mkdir -p "$l2/lib" "$l2/include/dftracer" "$TT/l2env"
lib "$l2/lib/libz9.so.1" libz9.so.1 'int z9(void){return 19;}'
lib "$TT/l2env/libz9.so.1" libz9.so.1 'int z9(void){return 19;}'
lib "$l2/lib/libdftracer_core.so.3" libdftracer_core.so.3 'int z9(void); int c(void){return z9();}' \
  -Wl,-rpath,"$l2/lib" "$l2/lib/libz9.so.1"
slim "$l2" L2
is "L2 check_copy with LD_LIBRARY_PATH" "$(LD_LIBRARY_PATH="$TT/l2env" cc_rc "$l2")" 0
run "$l2" lib 19 L2

# L3: as L1, but the bundled library name has a space.
l3="$TT/l3"; mkdir -p "$l3/lib" "$l3/lib64" "$l3/include/dftracer" "$TT/l3env"
lib "$l3/lib64/libextra plugin.so.1" "libextra plugin.so.1" 'int xp(void){return 21;}'
cp "$l3/lib64/libextra plugin.so.1" "$TT/l3env/"
lib "$l3/lib/libdftracer_core.so.3" libdftracer_core.so.3 'int xp(void); int c(void){return xp();}' \
  -Wl,-rpath,"$l3/lib" "$l3/lib64/libextra plugin.so.1"
slim "$l3" L3
is "L3 check_copy with LD_LIBRARY_PATH" "$(LD_LIBRARY_PATH="$TT/l3env" cc_rc "$l3")" 1

# L4: as L1, but the bundled library name has glob characters.
l4="$TT/l4"; mkdir -p "$l4/lib" "$l4/lib64" "$l4/include/dftracer" "$TT/l4env"
lib "$l4/lib64/libq[1].so.1" "libq[1].so.1" 'int q4(void){return 22;}'
cp "$l4/lib64/libq[1].so.1" "$TT/l4env/"
lib "$l4/lib/libdftracer_core.so.3" libdftracer_core.so.3 'int q4(void); int c(void){return q4();}' \
  -Wl,-rpath,"$l4/lib" "$l4/lib64/libq[1].so.1"
slim "$l4" L4
is "L4 check_copy with LD_LIBRARY_PATH" "$(LD_LIBRARY_PATH="$TT/l4env" cc_rc "$l4")" 1

# shq: each path stays one shell word.
for v in "a b" "o'neil" 'q"t' 'b\s' 'x&y|z;w' '(p)*' ''; do
  eval "set -- $(shq "$v")"
  is "shq [$v]" "$#:$1" "1:$v"
done

# The $ORIGIN rpath in the package link line survives an apostrophe.
prefix="$TT/p q/inst/dftracer"
libdir="$prefix/lib/custom-linux-o'neil"
core="$libdir/libdftracer_core.so.3"
eval "$(sed -n '/^  DFT_LIBS="\$(shq/p' "$cfg")"
eval "set -- $(printf '%s\n' "$DFT_LIBS" | sed 's/\$\$/$/g')"
is "link line words" "$#" 3
is "link line rpath" "$3" "-Wl,-rpath,\$ORIGIN/../dftracer/lib/custom-linux-o'neil"

# CMake gets a new HOME without the package registry, where git still finds
# the user's config and ~/ paths.
work="$TT/work"; mkdir -p "$work" "$TT/uh/.config/git" "$TT/uh/.cmake/packages/foo" "$TT/uh/certs" "$TT/shared"
printf '[http]\n\tproxy = http://proxy:1\n\tsslCAInfo = ~/certs/ca.pem\n[include]\n\tpath = .gitconfig.local\n' > "$TT/uh/.gitconfig"
printf '[url "https://mirror/"]\n\tinsteadOf = https://github.com/\n[include]\n\tpath = ../../../shared/xdg\n' > "$TT/uh/.config/git/config"
printf '[t]\n\tg = up\n' > "$TT/uh/.gitconfig.local"
printf '[t]\n\tx = up\n' > "$TT/shared/xdg"
printf '/other/build/tree\n' > "$TT/uh/.cmake/packages/foo/a"
: > "$TT/uh/certs/ca.pem"
(HOME="$TT/uh"; make_cmake_home "$work/home")
is "cmake home made" "$?" 0
is "cmake home has no registry" "$([ -e "$work/home/.cmake" ] && echo yes || echo no)" no
is "cmake home has the rest" "$(LC_ALL=C ls -A "$work/home" | tr '\n' ' ')" ".config .gitconfig .gitconfig.local certs "
gh() {
  (
    cd "$TT" && HOME="$TT/nohome" && unset XDG_CONFIG_HOME GIT_CONFIG_GLOBAL || exit 1
    cmake() { git config "$@"; }
    run_cmake "$@"
  )
}
is "cmake home keeps ~/.gitconfig" "$(gh --get http.proxy)" "http://proxy:1"
is "cmake home keeps ~/.gitconfig for --global" "$(gh --global --get http.proxy)" "http://proxy:1"
is "cmake home keeps the XDG git config" "$(gh --get url.https://mirror/.insteadof)" "https://github.com/"
is "cmake home keeps a relative include" "$(gh --get t.g)" up
is "cmake home keeps a relative XDG include" "$(gh --get t.x)" up
is "cmake home keeps ~/ paths" "$([ -f "$work/home/certs/ca.pem" ] && echo yes)" yes
(HOME="$TT/nohome"; make_cmake_home "$work/home2")
is "cmake home without a real home" "$?:$(ls -A "$work/home2")" "0:"
if [ -n "${BASH_VERSION-}" ]; then
  (shopt -s dotglob; HOME="$TT/uh"; make_cmake_home "$work/home4")
  is "cmake home with dotglob" "$?:$(LC_ALL=C ls -A "$work/home4" | tr '\n' ' ')" "0:.config .gitconfig .gitconfig.local certs "
fi
cmake() { printf '%s\n' "$HOME"; }
is "run_cmake HOME" "$(run_cmake)" "$work/home"
unset -f cmake

# pc_safe refuses pkg-config output that eval would run.
for v in '-I/x/pc$(id)x' '-I/x/`id`' '-I/x/pc(1)' '-I/x;id' '-I/x&id' '-I/x|id' \
  '-I/x>f' '-I/x<f' "-I/o'neil" '-I/q"t' "-I/x
id" '-I/x\$y' '-I/x\${shell id}' '-L/x -lfoo\'; do
  pc_safe "$v"; is "pc_safe refuses [$v]" "$?" 1
done
# In GBK, 0x81 joins the next byte into one character. The payloads hide a
# backtick from sed (\ 0x81 `) or from bash (0x81 \ `) unless configure runs
# in the C locale.
if localedef -i zh_CN -f GBK "$TT/zh_CN.GBK" 2>/dev/null &&
  [ "$(LOCPATH="$TT" LC_ALL=zh_CN.GBK locale charmap 2>/dev/null)" = GBK ]; then
  printf '%s\n' '. "$1"' 'pc_safe "$2" && eval "set -- $2"' > "$TT/gbk.sh"
  a=$(printf '\201'); b=$(printf '\201\134')
  for s in sh bash; do
    command -v "$s" > /dev/null || continue
    for p in "-I/x\\$a\`touch $TT/ran #$a\`" "-I/x$b\`touch $TT/ran #$b\`"; do
      rm -f "$TT/ran"
      LOCPATH="$TT" LC_ALL=zh_CN.GBK "$s" "$TT/gbk.sh" "$TT/fns.sh" "$p" 2>/dev/null
      is "GBK pkg-config output runs nothing in $s" "$([ -e "$TT/ran" ] && echo ran || echo no)" no
    done
  done
else
  echo "skip GBK checks: cannot build or load zh_CN.GBK"
fi
for v in '-I/usr/include/dftracer -L/usr/lib -ldftracer_core' '-I/x/a\ b/include' \
  '-I/proj/R\&D/include' "-I/o\\'neil" '-I/x\(1\)'; do
  pc_safe "$v"; is "pc_safe accepts [$v]" "$?" 0
done

# try_flags rejects a header newer than its library.
h="$TT/hdr"; mkdir -p "$h/plain/dftracer" "$h/shared/dftracer"
api='struct DFTracerData; struct DFTracerEventType;
struct DFTracerData* initialize_typed_region(const char*, const struct DFTracerEventType*);
int dftracer_is_active(void);'
printf '%s\n' "$api" > "$h/plain/dftracer/dftracer.h"
printf '#define DFTRACER_HAS_SHARED_INIT 1\n%s\n' "$api" > "$h/shared/dftracer/dftracer.h"
lib "$h/libold.so" libold.so 'void* initialize_typed_region(const char* n, const void* t){(void)n;(void)t;return 0;}'
lib "$h/libnew.so" libnew.so 'void* initialize_typed_region(const char* n, const void* t){(void)n;(void)t;return 0;}
int dftracer_is_active(void){return 0;}'
probe() { (cd "$TT" && CC=gcc CFLAGS= try_flags "-I$h/$1" "-L$h -l$2" >/dev/null 2>&1); echo $?; }
is "try_flags: old header, old library" "$(probe plain old)" 0
is "try_flags: shared-init header, new library" "$(probe shared new)" 0
is "try_flags: shared-init header, old library" "$(probe shared old)" 1

echo "$fails failed"
[ "$fails" -eq 0 ]
