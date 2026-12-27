#Requires -Version 7.4
# SPDX-License-Identifier: MIT

[CmdletBinding()]
param([string] $GmpBinaryArchive)

$ErrorActionPreference = 'Stop'
$PSNativeCommandUseErrorActionPreference = $true
Set-StrictMode -Version Latest
. (Join-Path $PSScriptRoot 'Runtime.ps1')

$root = (Resolve-Path -LiteralPath (Join-Path $PSScriptRoot '../..')).ProviderPath
$cache = [IO.Directory]::CreateDirectory((Join-Path $root '.work/packaging')).FullName
$runtime = Get-Content -Raw -LiteralPath (Join-Path $root 'licenses/windows/runtime.json') |
    ConvertFrom-Json -AsHashtable
$archive = Get-VerifiedArchive $runtime.gmp.binary $GmpBinaryArchive $cache
$tar = (Get-Command tar.exe -CommandType Application | Select-Object -First 1).Source
$members = @('mingw64/lib/libgmp.dll.a', 'mingw64/bin/libgmp-10.dll')
$stage = [IO.Directory]::CreateDirectory((Join-Path $cache ("gmp-" + [guid]::NewGuid().ToString('N')))).FullName
try {
    & $tar -xf $archive -C $stage @members
    foreach ($member in $members) {
        $path = Join-Path $cache $member
        $null = [IO.Directory]::CreateDirectory((Split-Path -Parent $path))
        [IO.File]::Move((Join-Path $stage $member), $path, $true)
    }
} finally {
    Remove-StagingDirectory $stage $cache
}
(Join-Path $cache $members[0]).Replace('\', '/')
