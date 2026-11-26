# Verify the pinned, minimal Delayed3 vendor snapshot and project5 upload paths.
# This script only reads source files and Git state; it creates no output files.
# Run from either the repository root or project5_fast_scoring.
[CmdletBinding()]
param()

Set-StrictMode -Version Latest
$ErrorActionPreference = 'Stop'

$projectRoot = Split-Path -Parent $PSScriptRoot
$repositoryRoot = Split-Path -Parent $projectRoot
$projectPrefix = (Split-Path -Leaf $projectRoot) + '/'
$vendorRoot = Join-Path $projectRoot 'vendor/delayed3'
$manifestPath = Join-Path $vendorRoot 'provenance.json'

if (-not (Test-Path -LiteralPath (Join-Path $repositoryRoot '.git'))) {
    throw 'Run this validator from the checked-out project repository.'
}
if (-not (Test-Path -LiteralPath $manifestPath -PathType Leaf)) {
    throw 'Missing vendor/delayed3/provenance.json.'
}

$manifest = Get-Content -LiteralPath $manifestPath -Raw -Encoding UTF8 | ConvertFrom-Json
$sources = @($manifest.files)
if ($sources.Count -ne 19) {
    throw "Expected 19 pinned source entries; provenance.json lists $($sources.Count)."
}
if ($manifest.commit -ne 'f0c887c71b0d3ddb189685ebe8707937b24b71b1') {
    throw 'The vendor manifest does not identify the reviewed Delayed3 commit.'
}
if ($manifest.repository -ne 'https://github.com/paul33818236/DataMining_Project') {
    throw 'The vendor manifest does not identify the expected Delayed3 repository.'
}

$vendorAbsolute = [IO.Path]::GetFullPath($vendorRoot).TrimEnd('\', '/')
$vendorPrefix = $vendorAbsolute + [IO.Path]::DirectorySeparatorChar
$knownPaths = @{}
foreach ($entry in $sources) {
    $relativePath = [string]$entry.local_path
    if ([string]::IsNullOrWhiteSpace($relativePath) -or
        [IO.Path]::IsPathRooted($relativePath) -or
        $knownPaths.ContainsKey($relativePath)) {
        throw "Invalid or duplicate vendor source path: $relativePath"
    }
    $knownPaths[$relativePath] = $true
    $absolutePath = [IO.Path]::GetFullPath((Join-Path $vendorRoot $relativePath))
    if (-not $absolutePath.StartsWith($vendorPrefix, [StringComparison]::OrdinalIgnoreCase)) {
        throw "Vendor source escapes its snapshot folder: $relativePath"
    }
    if (-not (Test-Path -LiteralPath $absolutePath -PathType Leaf)) {
        throw "Missing vendor source: $relativePath"
    }
    if ([string]$entry.sha256 -notmatch '^[0-9a-fA-F]{64}$') {
        throw "Invalid SHA-256 in manifest for: $relativePath"
    }
    $sourceFile = Get-Item -LiteralPath $absolutePath
    if ($sourceFile.Length -ne [long]$entry.bytes) {
        throw "Vendor source size mismatch: $relativePath"
    }
    $sourceHash = (Get-FileHash -LiteralPath $absolutePath -Algorithm SHA256).Hash
    if ($sourceHash -ine [string]$entry.sha256) {
        throw "Vendor source SHA-256 mismatch: $relativePath"
    }
}

# These are integration-authored metadata, not unchanged upstream source files.
$knownPaths['provenance.json'] = $true
$knownPaths['VENDOR_NOTES.md'] = $true
foreach ($file in Get-ChildItem -LiteralPath $vendorRoot -Recurse -File) {
    $relativePath = $file.FullName.Substring($vendorAbsolute.Length + 1) -replace '\\', '/'
    if (-not $knownPaths.ContainsKey($relativePath)) {
        throw "Unlisted file in the minimal vendor snapshot: $relativePath"
    }
}
Write-Output "PASS provenance: 19 source files match size and SHA-256 at $($manifest.commit)."

function Get-GitPaths {
    param([string[]]$GitArguments)
    $lines = @(& git -C $repositoryRoot --no-optional-locks -c core.quotepath=false @GitArguments)
    if ($LASTEXITCODE -ne 0) {
        throw ('Git read-only inspection failed: ' + ($GitArguments -join ' '))
    }
    $lines | Where-Object { -not [string]::IsNullOrWhiteSpace($_) }
}

# Inspect what is new or changed, including already staged changes. Do not stage
# anything and do not inspect ignored prediction caches or running-process logs.
$untracked = @(Get-GitPaths -GitArguments @('ls-files', '--others', '--exclude-standard', '--', $projectPrefix))
$modified = @(Get-GitPaths -GitArguments @('diff', '--name-only', '--', $projectPrefix))
$staged = @(Get-GitPaths -GitArguments @('diff', '--cached', '--name-only', '--', $projectPrefix))
$candidates = @(@($untracked) + @($modified) + @($staged) |
    Where-Object { $_.StartsWith($projectPrefix, [StringComparison]::Ordinal) } |
    Sort-Object -Unique)

$forbiddenDirectory = '(^|/)(data|datasets|public-data|output-data|logs|\.runtime|runtime|library|r-library|\.Rproj\.user|\.vscode)/'
$forbiddenExtension = '\.(rds|rdata|rda|rhistory|exe|dll|so|dylib|rdb|rdx|zip|7z|tar|gz|pem|key|p12|pfx|env)$'
$forbiddenFilename = '(^|/)(comparison_summary\.txt|\.Rhistory|\.RData|\.env|Thumbs\.db|desktop\.ini|Rplots\.pdf|id_(rsa|dsa|ecdsa|ed25519)(\.pub)?)$'
$forbidden = @($candidates | Where-Object {
    $_ -match $forbiddenDirectory -or $_ -match $forbiddenExtension -or $_ -match $forbiddenFilename
})
if ($forbidden.Count) {
    $details = $forbidden -join [Environment]::NewLine
    throw ("Forbidden project5 Git upload candidate(s):" + [Environment]::NewLine + $details)
}

Write-Output "PASS Git upload candidates: $($candidates.Count) project5 paths; no data, predictions, logs, runtime, package library or key paths."
Write-Output 'PROVENANCE_VALIDATION_PASSED'
