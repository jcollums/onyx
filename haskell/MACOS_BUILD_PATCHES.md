# Build patches for new macOS / Apple Silicon

Notes captured while getting the C-dependency build (`./pre-dependencies` +
`./build-dependencies`) working on macOS 15 (Darwin 25) / Apple Silicon with a
modern Xcode toolchain (new `ld`). Collected here so we can turn them into a PR.

## Environment
- macOS 15.x, Apple Silicon (arm64)
- Homebrew prefix: `/opt/homebrew` (Intel default `/usr/local` no longer applies)
- Apple `ld` (the classic linker flags below are removed/obsolete)
- Python only available as `python3` (no unversioned `python`)

---

## 1. `haskell/pre-dependencies` — hardcoded Intel Homebrew paths
The macOS branch hardcodes `/usr/local/...`, which is the Intel Homebrew prefix.
On Apple Silicon, Homebrew lives at `/opt/homebrew`.

Current:
```sh
ln -f -s /usr/local/opt/openal-soft/lib/pkgconfig/openal.pc /usr/local/lib/pkgconfig/openal.pc
ln -f -s /usr/local/opt/python/libexec/bin/python /usr/local/bin/python
```

Fix idea: derive the prefix from `brew --prefix` instead of hardcoding, e.g.
```sh
BREW_PREFIX="$(brew --prefix)"
ln -f -s "$BREW_PREFIX/opt/openal-soft/lib/pkgconfig/openal.pc" "$BREW_PREFIX/lib/pkgconfig/openal.pc"
```
Python: `brew install python` now provides `python` only under
`$(brew --prefix)/opt/python@3.x/libexec/bin`; either symlink from there or add
that dir to PATH. (In this build I instead put it on PATH for the make step.)

What I actually did this run (manual, equivalent to the openal symlink):
```sh
ln -f -s /opt/homebrew/opt/openal-soft/lib/pkgconfig/openal.pc /opt/homebrew/lib/pkgconfig/openal.pc
```
and ran the dependency `make` with
`PATH=/opt/homebrew/bin:/opt/homebrew/opt/python@3.14/libexec/bin:$PATH`.

---

## 2. vorbis `-force_cpusubtype_ALL` (submodule: xiph/vorbis)
`libs/vorbis/configure.ac` (and generated `configure`) add the obsolete
`-force_cpusubtype_ALL` flag in the Darwin branch. Apple's modern `ld` rejects it:
```
ld: unknown options: -force_cpusubtype_ALL
```
Lines ~205-207 of `configure.ac`:
```
DEBUG="-DDARWIN -fno-common -force_cpusubtype_ALL -Wall -g -O0 -fsigned-char"
CFLAGS="-DDARWIN -fno-common -force_cpusubtype_ALL -Wall -g -O3 -ffast-math -fsigned-char"
PROFILE="-DDARWIN -fno-common -force_cpusubtype_ALL -Wall -g -pg -O3 -ffast-math -fsigned-char"
```
Fix: remove `-force_cpusubtype_ALL` from those three lines.
CAPTURED IN-REPO: rather than editing the vorbis submodule (which the parent
repo can't track), the `vorbis` target in `haskell/dependencies/Makefile` now
runs a `sed` to strip the flag from `configure.ac` right before `./autogen.sh`
(which regenerates `configure` from it). The submodule stays pristine in git;
the flag is stripped at build time. No fork/submodule bump needed.

---

## 3. opus & flac `LDFLAGS="-lssp"` (onyx: haskell/dependencies/Makefile)
The `opus` and `flac` targets pass `LDFLAGS="-lssp"`. `libssp` is a MinGW/Windows
thing; it does not exist on macOS:
```
ld: library 'ssp' not found
```
On macOS the stack-protector symbols are already in libSystem, so the flag is
unnecessary. Fix: make `-lssp` conditional on the Windows (`MINGW*`) build only,
or drop it from these two targets on macOS.

---

## 4. libsndfile ALAC vs C23 default (onyx: haskell/dependencies/Makefile)
New Apple clang defaults to **C23** (you can see `-std=gnu23` in the ogg build
output). In C23, `true`, `false`, and `bool` are reserved/predefined. libsndfile
1.0.31's vendored ALAC decoder defines them itself:
```c
// src/ALAC/alac_decoder.c
typedef enum
{	false = 0,
	true = 1
} bool ;
```
which now fails with:
```
src/ALAC/alac_decoder.c:42:3: error: expected identifier
... expected ';' after enum
```
Fix: build libsndfile with an older C standard. Added `CFLAGS="-std=gnu11"` to the
`libsndfile` configure line in `haskell/dependencies/Makefile`. (Only libsndfile
needs this — the other libs compile clean under C23.)

---

## 5. mpg123-bindings can't find mpg123.h / libmpg123 (onyx: haskell/stack-local)
The Haskell build (`./stack-local build`) failed configuring `mpg123-bindings`:
```
* Missing (or bad) header file: mpg123.h
* Missing (or bad) C library: mpg123
```
mpg123 is brew-installed, but on Apple Silicon Homebrew is at `/opt/homebrew`,
which is NOT a default compiler/linker search path (on Intel, `/usr/local` is,
so this "just worked"). `stack-local` only adds `dependencies/root` to
`--extra-include-dirs` / `--extra-lib-dirs`.

Fix: in `stack-local`, on Darwin, also pass `$(brew --prefix)/include` and
`$(brew --prefix)/lib` via `--extra-include-dirs` / `--extra-lib-dirs`.
(Also covers the rubberband headers. openal-soft is keg-only and resolved via
its pkg-config file instead — see patch #1.)

---

## 6. freetype2-0.2.0 bundled gzip: `unknown type name 'Byte'` (onyx: stack.yaml + new header)
`freetype2-0.2.0` (from the LTS snapshot) compiles its bundled gzip, whose
`freetype2/src/gzip/ftzconf.h` does:
```c
#if !defined(MACOS) && !defined(TARGET_OS_MAC)
typedef unsigned char  Byte;
#endif
```
On modern macOS `TARGET_OS_MAC` is defined (via `<TargetConditionals.h>`), so
the typedef is skipped -- but the bundled gzip never includes `<MacTypes.h>`
(its expected source of `Byte`), giving `unknown type name 'Byte'`. The package
offers no flag to use system zlib/freetype (and brew freetype isn't installed).

Fix: add `haskell/macos-freetype-byte-fix.h` (one line:
`typedef unsigned char Byte;`) and force-include it for just freetype2 via
`stack.yaml`:
```yaml
ghc-options:
  freetype2: -optc-include -optc@ONYX_HS_DIR@/macos-freetype-byte-fix.h
```
CAPTURED IN-REPO (no absolute path): `-optc-include` resolves relative to the
package build dir (a temp dir), not the project, so it needs an absolute path --
which stack.yaml can't compute. Instead stack.yaml carries the `@ONYX_HS_DIR@`
placeholder, and `./stack-local` `sed`s it to this directory's absolute path
into a generated config (`.stack-local-resolved.yaml`, gitignored, kept in the
same dir so relative package paths still resolve) which it points `STACK_YAML`
at. Portable across machines/clones. The force-included typedef is identical to
the one freetype2 already emits on non-macOS, so it's harmless cross-platform.
(You must build via `./stack-local`, not bare `stack`, for the placeholder to
resolve -- which BUILD.md already requires.)

---

## 7. fltkhs bundled zlib: `fdopen` macro breaks SDK stdio.h (onyx: haskell/stack-local)
`fltkhs-0.8.0.3` (mtolly/fltkhs git fork) bundles FLTK, which bundles an old
zlib. Building `zutil.o` fails:
```
.../MacOSX26.5.sdk/usr/include/_stdio.h:322:7: error: expected identifier or '('
  322 | FILE *fdopen(int, const char *) ...
note: expanded from macro 'fdopen'
  147 | #        define fdopen(fd,mode) NULL /* No fdopen() */
```
`fltk-master/zlib/zutil.h` has:
```c
#if defined(MACOS) || defined(TARGET_OS_MAC)
#  define OS_CODE  7
#  ifndef Z_SOLO
#    if defined(__MWERKS__) && ...
#      include <unix.h>
#    else
#      ifndef fdopen
#        define fdopen(fd,mode) NULL /* No fdopen() */   <-- line 147
#      endif
#    endif
#  endif
#endif
```
On modern macOS `TARGET_OS_MAC` is defined, so this pre-OS-X "Classic Mac OS"
branch clobbers the real `fdopen` and corrupts the SDK `<stdio.h>` declaration.

Fix: define `fdopen` to itself (identity macro) so the `#ifndef fdopen` guard
skips the bad redefinition; real `fdopen` calls expand unchanged. FLTK's
`makeinclude.in` substitutes `@CPPFLAGS@` into its CFLAGS, so exporting
`CPPFLAGS="-Dfdopen=fdopen"` in `stack-local` (Darwin branch) reaches the
bundled zlib compile. The upstream-friendly fix is to update the bundled zlib
(>=1.2.12 fixed this) in the mtolly/fltkhs fork.

---

## 8. fltkhs bundled libpng: Classic Mac OS `<fp.h>` (onyx: haskell/stack-local + shim)
After fixing #7, the bundled libpng fails:
```
pngpriv.h:524:16: fatal error: 'fp.h' file not found
```
`fltk-master/png/pngpriv.h`:
```c
#  if (defined(__MWERKS__) && defined(macintosh)) || ... || defined(TARGET_OS_MAC)
#    if !defined(__MATH_H__) && !defined(__MATH_H) && !defined(__cmath__)
#      include <fp.h>      /* Classic Mac OS math header, gone on modern macOS */
#    endif
#  else
#    include <math.h>
#  endif
```
`TARGET_OS_MAC` is defined, so it tries `<fp.h>` instead of `<math.h>`.

Fix (low blast radius): add `haskell/macos-compat/fp.h` containing just
`#include <math.h>`, and add that dir to the C include path on macOS via
`stack-local` (`-I$BUILD_DIR/macos-compat` in CPPFLAGS). Only code that asks for
`<fp.h>` is affected. Upstream-friendly fix: update bundled libpng in the
mtolly/fltkhs fork.

---

## 9. fltkhs FLTK Cocoa backend: obsoleted CoreGraphics API (onyx: haskell/stack-local)
`fltk-master/src/Fl_cocoa.mm:4526` calls `CGWindowListCreateImageFromArray`,
which Apple marked "obsoleted in macOS 15.0" (removed from the SDK headers, we
build against SDK 26.5):
```
Fl_cocoa.mm:4526: error: 'CGWindowListCreateImageFromArray' is unavailable:
                  obsoleted in macOS 15.0 - Please use ScreenCaptureKit instead.
```
An "obsoleted" symbol is a hard error only when the deployment target is >= the
obsoletion version. Building with an earlier deployment target demotes it to an
(allowed) deprecation warning -- and fixes any sibling >=15.0 obsoletions at
once, rather than patching individual calls.

Fix: in `stack-local` (Darwin) export `MACOSX_DEPLOYMENT_TARGET=14.0` and add
`-mmacosx-version-min=14.0` to CPPFLAGS. Side effects, both harmless:
  * `ld: warning: building for macOS-14.0, but linking with dylib ... built for
    newer version 26.0` for the prebuilt C deps / GHC libs -- link still works.
  * inline-c in onyx-ffmpeg prints FFmpeg `channel_layout`
    `-Wdeprecated-declarations` warnings (rendered with an `error:`-looking
    header) -- NON-fatal, onyx-ffmpeg registers fine. (Cosmetic; the real
    upstream cleanup is migrating to FFmpeg's new `ch_layout` API.)
Upstream-friendly fix: update the bundled FLTK in mtolly/fltkhs to a version
that drops the obsoleted CG call.

---

## Status of patches
All of the below are captured in the onyx repo itself (no upstream forks or
submodule bumps required) and verified by a full `./stack-local build`:
- [x] Makefile vorbis target: sed-strip -force_cpusubtype_ALL at build time
- [x] Makefile -lssp removed (opus, flac)
- [x] Makefile libsndfile CFLAGS=-std=gnu11 (C23 ALAC fix)
- [x] stack-local: add brew prefix include/lib dirs (mpg123, rubberband)
- [x] stack.yaml + stack-local: freetype2 force-include Byte typedef via
      @ONYX_HS_DIR@ placeholder resolved into .stack-local-resolved.yaml
- [x] stack-local: export CPPFLAGS=-Dfdopen=fdopen (fltkhs bundled zlib)
- [x] stack-local: -I macos-compat (fp.h shim for fltkhs bundled libpng)
- [x] stack-local: MACOSX_DEPLOYMENT_TARGET=14.0 (fltkhs obsoleted CG API)

The one thing NOT in the repo is the `openal.pc` symlink from patch #1 -- it is
created by `./pre-dependencies` (which writes into the Homebrew prefix), and that
script's macOS branch still hardcodes `/usr/local`; on Apple Silicon it needs
`$(brew --prefix)`. See patch #1 for the suggested `pre-dependencies` change
(left as a manual/one-time step here since pre-dependencies installs system
packages).
