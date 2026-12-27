# Package Utsuroi for Windows x64

Extract the release ZIP on Windows 10 or 11. Open `studio/index.html` in a
browser to use Utsuroi Studio offline. For the CLI, run `.\utsuroi.exe --help`
from PowerShell in the extracted folder and keep `libgmp-10.dll` alongside
`utsuroi.exe`.

## Build the release CLI

Use a Git checkout of the release commit, x64 PowerShell 7.4 or later,
`tar.exe` with Zstandard support, and the official Windows x64 builds of
GHC 9.14.1 and cabal-install 3.18.2.0. Put `ghc-9.14.1.exe` and
`cabal.exe` on PATH, then run the commands below from the checkout root.
[GHC 9.14.1](https://downloads.haskell.org/ghc/9.14.1/) ·
[cabal-install 3.18.2.0](https://downloads.haskell.org/cabal/cabal-install-3.18.2.0/)

```powershell
$work = '.work/windows-build'
New-Item -ItemType Directory -Force -Path $work | Out-Null
$packageRoot = (Get-Location).ProviderPath.Replace('\', '/')
$importLibrary = & .\tools\windows\Prepare-Gmp.ps1
@"
packages: "$packageRoot"
active-repositories: :none
write-ghc-environment-files: never
package utsuroi
  ghc-options: -fobject-determinism -optl-Wl,--no-insert-timestamp -optl-Wl,--whole-archive "-optl$importLibrary" -optl-Wl,--no-whole-archive
"@ | Set-Content -LiteralPath "$work/release.project" -Encoding utf8NoBOM
@"
remote-repo-cache: $work/cabal-cache
store-dir: $work/cabal-store
logs-dir: $work/cabal-logs
"@ | Set-Content -LiteralPath "$work/cabal.config" -Encoding utf8NoBOM
cabal "--config-file=$work/cabal.config" build exe:utsuroi --offline `
  "--project-file=$work/release.project" "--builddir=$work/build" `
  --with-compiler=ghc-9.14.1 --prefix=C:/Utsuroi `
  --disable-response-files --ar-options=--rsp-quoting=posix
```

`Prepare-Gmp.ps1` checks the pinned SHA-256 of the MSYS2 archive and returns
the absolute path of its import library. The link flags keep GNU MP in a
replaceable DLL. Keep the CLI's COFF symbol table so the packaging check can
inspect the GMP linkage.

## Assemble and check the ZIP

```powershell
& .\tools\windows\Package.ps1 -Plan "$work/build/cache/plan.json" -Revision HEAD
```

The script takes the executable from the Cabal plan and bundles the Studio,
examples, documentation, and licenses tracked at the revision you supply.
It checks the Windows DLL imports and GNU MP thunks, runs the CLI with the
Windows system PATH, then writes `dist/utsuroi-<version>-windows-x64.zip`
and its `.sha256` file. `BUILD-INFO.json` records the source revision, compiler,
dependency notices, binary hashes, and DLL imports. Using identical inputs
with the same PowerShell tooling yields identical ZIP contents and checksum.

Use `-GmpBinaryArchive` with either script to supply the pinned MSYS2 binary
archive yourself. Use `-GmpSourceArchive` with `Package.ps1` to supply the
pinned source archive. Both archive identities are in
[runtime.json](../../licenses/windows/runtime.json). The scripts cache
downloads under `.work/packaging/`. Use the packager's `-Ghc` to specify a
different path to the same toolchain or `-OutputDirectory` to choose where
the ZIP and checksum are written.

[Windows distribution notices](../../licenses/README.md)
