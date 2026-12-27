# Windows distribution notices

`utsuroi.exe` uses GNU MP 6.3.0 through the replaceable `libgmp-10.dll` from
MSYS2 MINGW64 package revision 2. This distribution uses the GNU Lesser
General Public License version 3 or later for GNU MP and its use in the
combined work. The original Utsuroi code and examples use the [MIT license](../LICENSE).
The ZIP contains GNU MP's copyright and license texts in `licenses/GNU-MP/`.
[GNU MP copying terms](https://gmplib.org/manual/Copying.html) ·
[GNU LGPL 3.0](https://spdx.org/licenses/LGPL-3.0-or-later.html)

## Replace or rebuild the GNU MP DLL

You may modify GNU MP and reverse engineer the combined work to debug those
modifications. Close the CLI, keep a copy of the supplied `libgmp-10.dll`,
and replace it beside `utsuroi.exe` with an interface-compatible Windows x64
build of the same name. Use the GNU MP 6.3.0 ABI with 64-bit limbs and zero
nail bits. Restore the supplied DLL to return to the original build.

The ZIP includes the exact corresponding source at
`licenses/sources/mingw-w64-gmp-6.3.0-2.src.tar.zst`. The archive contains the
GNU MP source and signature, the MSYS2 patches, and the `PKGBUILD` recipe.
Use an MSYS2 MSYS shell with the build prerequisites and GNU MP signing key.
Extract the source archive and run the following from the directory containing
`PKGBUILD`. Take `mingw64/bin/libgmp-10.dll` from the resulting binary package.
[MSYS2 package building](https://www.msys2.org/wiki/Creating-Packages/) ·
[GNU MP releases and signing key](https://gmplib.org/)

```sh
MINGW_ARCH=mingw64 makepkg-mingw -s
```

## Other runtime components

- The Haskell libraries and GHC runtime are statically linked into the CLI.
  The Cabal dependency closure and notice paths are in `BUILD-INFO.json`.
  The notices for the bundled Haskell libraries and for libffi 3.5.2
  (`Cffi-6` in GHC 9.14.1) are in `licenses/windows/`.
  [GHC 9.14.1 source](https://downloads.haskell.org/ghc/9.14.1/)
- The ZIP contains the MinGW-w64 14.0.0 alpha runtime and header notices,
  winpthreads notice, and LLVM compiler-rt 20.1.7 notice from the GHC
  Windows distribution in `licenses/GHC-toolchain/`.
  [GHC Windows toolchain](https://downloads.haskell.org/ghc/mingw/0.9/)
- The GNU MP DLL uses the MSYS2 MinGW-w64 runtime at commit
  `0605217f5d60257a53ec875e2e4ff36a3e14f825` and was built with GCC 13.2.0.
  The runtime notices and GCC Runtime Library Exception are in
  `licenses/windows/`. The referenced GNU GPL texts are in `licenses/GNU-MP/`.
  [MinGW-w64 source](https://github.com/mirror/mingw-w64/tree/0605217f5d60257a53ec875e2e4ff36a3e14f825) ·
  [GCC Runtime Library Exception](https://github.com/gcc-mirror/gcc/blob/releases/gcc-13.2.0/COPYING.RUNTIME)

Windows supplies the system DLLs recorded in `BUILD-INFO.json`.

The Windows packaging tools adapt code from
[Itonami](https://github.com/M-simplifier/itonami) and
[Ametsuchi](https://github.com/M-simplifier/ametsuchi).
Copyright 2026 Masaya Shirasawa. Distributed under the MIT license.
