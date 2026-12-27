# SPDX-License-Identifier: MIT
# Archive handling adapted from Itonami and Ametsuchi.
# Copyright (c) 2026 Masaya Shirasawa

function Get-Sha256([string] $Path) {
    (Get-FileHash -LiteralPath $Path -Algorithm SHA256).Hash.ToLowerInvariant()
}

function Get-VerifiedArchive($Package, [string] $ProvidedPath, [string] $Cache) {
    if ($ProvidedPath) {
        $archive = (Resolve-Path -LiteralPath $ProvidedPath).ProviderPath
    } else {
        $archive = Join-Path $Cache $Package.file
        if (!(Test-Path -LiteralPath $archive -PathType Leaf)) {
            $partial = "$archive.$([guid]::NewGuid().ToString('N')).download"
            try {
                Invoke-WebRequest -Uri $Package.url -OutFile $partial -TimeoutSec 45
                if ((Get-Sha256 $partial) -ne $Package.sha256) {
                    throw "SHA-256 mismatch for $($Package.url)."
                }
                [IO.File]::Move($partial, $archive, $true)
            } finally {
                [IO.File]::Delete($partial)
            }
        }
    }
    if ((Get-Sha256 $archive) -ne $Package.sha256) {
        throw "SHA-256 mismatch for $archive."
    }
    $archive
}

function Remove-StagingDirectory([string] $Path, [string] $Parent) {
    if ([IO.Directory]::Exists($Path)) {
        $directory = Get-Item -LiteralPath $Path -Force
        $parentPath = (Resolve-Path -LiteralPath $Parent).ProviderPath
        if ($directory.Parent.FullName -eq $parentPath -and
            !$directory.Attributes.HasFlag([IO.FileAttributes]::ReparsePoint)) {
            Remove-Item -LiteralPath $directory.FullName -Recurse -Force
        }
    }
}
