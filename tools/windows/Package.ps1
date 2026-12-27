#Requires -Version 7.4
# SPDX-License-Identifier: MIT
# Packaging checks adapted from Itonami and Ametsuchi.
# Copyright (c) 2026 Masaya Shirasawa

[CmdletBinding()]
param(
    [Parameter(Mandatory)] [string] $Plan,
    [string] $Executable,
    [string] $Revision = 'HEAD',
    [string] $Ghc = 'ghc-9.14.1',
    [string] $GmpBinaryArchive,
    [string] $GmpSourceArchive,
    [string] $OutputDirectory
)

$ErrorActionPreference = 'Stop'
$PSNativeCommandUseErrorActionPreference = $true
Set-StrictMode -Version Latest
. (Join-Path $PSScriptRoot 'Runtime.ps1')
. (Join-Path $PSScriptRoot 'Inspect-Pe.ps1')

function Get-HaskellNotices($BuildPlan, $Cli, [string] $NoticeRoot) {
    $notices = Get-Content -Raw -LiteralPath (Join-Path $NoticeRoot 'haskell.json') |
        ConvertFrom-Json -AsHashtable
    $byId = @{}
    foreach ($unit in $BuildPlan.'install-plan') { $byId.Add($unit.id, $unit) }
    $pending = [Collections.Generic.Stack[string]]::new()
    $visited = [Collections.Generic.HashSet[string]]::new([StringComparer]::Ordinal)
    $pending.Push($Cli.id)
    while ($pending.Count) {
        $id = $pending.Pop()
        if (!$visited.Add($id)) { continue }
        $unit = $byId[$id]
        if (!$unit) { throw "Cabal did not describe dependency $id." }
        foreach ($dependency in $unit['depends']) { $pending.Push($dependency) }
        if ($unit.'pkg-name' -eq 'utsuroi' -and $unit['style'] -eq 'local') { continue }
        $package = "$($unit.'pkg-name')-$($unit.'pkg-version')"
        $notice = "$package.txt"
        if ($unit.type -ne 'pre-existing' -or !$notices.Contains($package) -or
            !(Test-Path -LiteralPath (Join-Path $NoticeRoot $notice) -PathType Leaf)) {
            throw "Review the source and license notices for $id before making a release."
        }
        [ordered] @{
            package = $package
            license = $notices[$package]
            notice = "licenses/windows/$notice"
        }
    }
}

function Write-Zip([string] $Directory, [string] $Destination) {
    $paths = [string[]] @(Get-ChildItem -LiteralPath $Directory -Recurse -File -Force |
        ForEach-Object { [IO.Path]::GetRelativePath($Directory, $_.FullName).Replace('\', '/') })
    [Array]::Sort($paths, [StringComparer]::Ordinal)
    $zip = [IO.Compression.ZipFile]::Open($Destination, 'Create')
    try {
        foreach ($path in $paths) {
            $entry = $zip.CreateEntry($path, 'Optimal')
            $entry.LastWriteTime = [DateTimeOffset] '1980-01-01T00:00:00Z'
            $file = [IO.File]::OpenRead((Join-Path $Directory $path))
            try {
                $stream = $entry.Open()
                try { $file.CopyTo($stream) } finally { $stream.Dispose() }
            } finally {
                $file.Dispose()
            }
        }
    } finally {
        $zip.Dispose()
    }
}

if (!$IsWindows -or [Runtime.InteropServices.RuntimeInformation]::ProcessArchitecture -ne 'X64') {
    throw 'Run the packager in x64 PowerShell on Windows.'
}
$root = (Resolve-Path -LiteralPath (Join-Path $PSScriptRoot '../..')).ProviderPath
if (!$OutputDirectory) { $OutputDirectory = Join-Path $root 'dist' }
$destination = $ExecutionContext.SessionState.Path.GetUnresolvedProviderPathFromPSPath($OutputDirectory)
$git = (Get-Command git.exe -CommandType Application | Select-Object -First 1).Source
$tar = (Get-Command tar.exe -CommandType Application | Select-Object -First 1).Source
$ghcPath = (Get-Command $Ghc -CommandType Application | Select-Object -First 1).Source
$commit = & $git -C $root rev-parse --verify --end-of-options "$Revision^{commit}"
$buildPlan = Get-Content -Raw -LiteralPath $Plan | ConvertFrom-Json -AsHashtable
$components = @($buildPlan.'install-plan' | Where-Object {
    $_.'pkg-name' -eq 'utsuroi' -and $_['component-name'] -eq 'exe:utsuroi'
})
if ($components.Count -ne 1 -or !$components[0]['bin-file']) {
    throw 'Expected one exe:utsuroi binary in the Cabal plan.'
}
$cli = $components[0]
$version = $cli.'pkg-version'
if ($version -cnotmatch '^\d+(?:\.\d+)+$') {
    throw "Invalid Utsuroi version in $Plan."
}
$builtExe = (Resolve-Path -LiteralPath $cli.'bin-file').ProviderPath
if ($Executable) {
    $deliveryExe = (Resolve-Path -LiteralPath $Executable).ProviderPath
    if ($deliveryExe -ne $builtExe -and (Get-Sha256 $deliveryExe) -ne (Get-Sha256 $builtExe)) {
        throw 'The executable differs from the binary named in the Cabal plan.'
    }
} else {
    $deliveryExe = $builtExe
}

$cache = [IO.Directory]::CreateDirectory((Join-Path $root '.work/packaging')).FullName
$lock = [IO.File]::Open((Join-Path $cache 'package.lock'), 'OpenOrCreate', 'Write', 'None')
$scratch = Join-Path $cache ("stage-" + [guid]::NewGuid().ToString('N'))
try {
    $stage = [IO.Directory]::CreateDirectory((Join-Path $scratch 'package')).FullName
    $sourceZip = Join-Path $scratch 'tracked.zip'
    $releasePaths = @('LICENSE', 'README.md', 'README.ja.md', 'CHANGELOG.md', 'CONTRIBUTING.md',
        'docs', 'examples', 'licenses', 'studio', 'integrations', 'src', 'app', 'site',
        'tools', 'test', 'utsuroi.cabal', 'cabal.project')
    $members = @((& $git -C $root ls-tree --name-only $commit) | Where-Object { $_ -cin $releasePaths })
    if (!$members.Count) { throw 'The release commit has no distribution files.' }
    & $git -C $root archive --format=zip "--output=$sourceZip" $commit -- @members
    [IO.Compression.ZipFile]::ExtractToDirectory($sourceZip, $stage)
    foreach ($name in 'LICENSE', 'README.md', 'examples', 'licenses/README.md', 'studio/index.html') {
        if (!(Test-Path -LiteralPath (Join-Path $stage $name))) {
            throw "The release commit must include $name."
        }
    }

    $notices = Join-Path $stage 'licenses/windows'
    $runtime = Get-Content -Raw -LiteralPath (Join-Path $notices 'runtime.json') | ConvertFrom-Json -AsHashtable
    $compiler = & $ghcPath --numeric-version
    $target = & $ghcPath --print-target-platform
    if ($compiler -ne $runtime.ghc.version -or $target -ne $runtime.ghc.target -or
        !((& $ghcPath --info) -match [regex]::Escape($runtime.ghc.commit)) -or
        $buildPlan.'compiler-id' -ne "ghc-$compiler" -or
        $buildPlan.arch -ne 'x86_64' -or $buildPlan.os -ne 'windows' -or
        $buildPlan.'cabal-version' -ne $runtime.cabalVersion) {
        throw "Use the reviewed x64 Windows GHC $($runtime.ghc.version) and Cabal $($runtime.cabalVersion)."
    }
    $haskell = @(Get-HaskellNotices $buildPlan $cli $notices | Sort-Object { $_.package })
    $libDir = & $ghcPath --print-libdir
    $mingw = Join-Path (Split-Path -Parent $libDir) 'mingw'

    $gmpBinary = Get-VerifiedArchive $runtime.gmp.binary $GmpBinaryArchive $cache
    $gmpSource = Get-VerifiedArchive $runtime.gmp.source $GmpSourceArchive $cache
    $dllMember = 'mingw64/bin/libgmp-10.dll'
    & $tar -xf $gmpBinary -C $scratch $dllMember
    $dll = Join-Path $stage 'libgmp-10.dll'
    $exe = Join-Path $stage 'utsuroi.exe'
    Copy-Item -LiteralPath (Join-Path $scratch $dllMember) -Destination $dll
    Copy-Item -LiteralPath $deliveryExe -Destination $exe
    $readObj = Join-Path $mingw 'bin/llvm-readobj.exe'
    $nm = Join-Path $mingw 'bin/llvm-nm.exe'
    $exePe = Get-PeReport $readObj $exe
    $dllPe = Get-PeReport $readObj $dll
    $gmpThunks = Test-GmpImportThunks $nm $exe $exePe

    $sourceFolder = [IO.Directory]::CreateDirectory((Join-Path $stage 'licenses/sources')).FullName
    Copy-Item -LiteralPath $gmpSource -Destination (Join-Path $sourceFolder $runtime.gmp.source.file)
    $gmpVersion = ($runtime.gmp.version -split '-')[0]
    $gmpTarball = "mingw-w64-gmp/gmp-$gmpVersion.tar.xz"
    & $tar -xf $gmpSource -C $scratch $gmpTarball
    $gmpLicenses = @('COPYING', 'COPYINGv2', 'COPYINGv3', 'COPYING.LESSERv3')
    & $tar -xf (Join-Path $scratch $gmpTarball) -C $scratch ($gmpLicenses | ForEach-Object { "gmp-$gmpVersion/$_" })
    $gmpLicenseFolder = [IO.Directory]::CreateDirectory((Join-Path $stage 'licenses/GNU-MP')).FullName
    foreach ($file in $gmpLicenses) {
        Copy-Item -LiteralPath (Join-Path $scratch "gmp-$gmpVersion/$file") -Destination $gmpLicenseFolder
    }
    $toolchainNotices = [IO.Directory]::CreateDirectory((Join-Path $stage 'licenses/GHC-toolchain')).FullName
    $builtWith = [ordered] @{
        'MinGW-w64-LICENSE.txt' = 'crt/COPYING'
        'MinGW-w64-runtime.txt' = 'crt/COPYING.MinGW-w64-runtime.txt'
        'MinGW-w64-headers.txt' = 'headers/COPYING.MinGW-w64.txt'
        'MinGW-w64-winpthreads.txt' = 'winpthreads/COPYING'
        'LLVM-compiler-rt.txt' = 'compiler-rt/LICENSE'
    }
    foreach ($file in $builtWith.Keys) {
        $original = Join-Path $mingw "share/licenses/$($builtWith[$file])"
        Copy-Item -LiteralPath $original -Destination (Join-Path $toolchainNotices $file)
    }

    $previousPath = $env:Path
    Push-Location -LiteralPath $stage
    try {
        $env:Path = "$env:SystemRoot\System32;$env:SystemRoot"
        $reportedVersion = ((& $exe --version) -join [char] 10).Trim()
        if ($reportedVersion -cnotin @($version, "utsuroi $version")) {
            throw "Expected version $version from the staged CLI, got '$reportedVersion'."
        }
    } finally {
        $env:Path = $previousPath
        Pop-Location
    }
    [ordered] @{
        version = $version
        revision = $commit
        compiler = "ghc-$compiler"
        compilerCommit = $runtime.ghc.commit
        target = $target
        cabal = $buildPlan.'cabal-version'
        haskellPackages = $haskell
        ghcNativeRuntime = [ordered] @{
            libffi = $runtime.ghc.libffi
            compilerRt = $runtime.ghc.compilerRt
            mingw = $runtime.ghc.mingw
        }
        gmp = [ordered] @{
            version = $runtime.gmp.version
            sourceSha256 = $runtime.gmp.source.sha256
            mingwCommit = $runtime.gmp.mingwCommit
            gcc = $runtime.gmp.gcc
        }
        binaries = @(
            [ordered] @{
                file = 'utsuroi.exe'
                sha256 = Get-Sha256 $exe
                imports = @($exePe.Imports.Keys | Sort-Object)
                gmpImportThunks = $gmpThunks
            },
            [ordered] @{
                file = 'libgmp-10.dll'
                sha256 = Get-Sha256 $dll
                imports = @($dllPe.Imports.Keys | Sort-Object)
            }
        )
    } | ConvertTo-Json -Depth 6 | Set-Content -LiteralPath (Join-Path $stage 'BUILD-INFO.json') -Encoding utf8NoBOM

    $zipName = "utsuroi-$version-windows-x64.zip"
    $pending = Join-Path $scratch $zipName
    Write-Zip $stage $pending
    $digest = Get-Sha256 $pending
    "$digest  $zipName" | Set-Content -LiteralPath "$pending.sha256" -Encoding ascii
    $null = [IO.Directory]::CreateDirectory($destination)
    $zip = Join-Path $destination $zipName
    [IO.File]::Move($pending, $zip, $true)
    [IO.File]::Move("$pending.sha256", "$zip.sha256", $true)
    [pscustomobject] @{ Zip = $zip; SHA256 = $digest; Bytes = (Get-Item -LiteralPath $zip).Length }
} finally {
    try {
        Remove-StagingDirectory $scratch $cache
    } finally {
        $lock.Dispose()
    }
}
