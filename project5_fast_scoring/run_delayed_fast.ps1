param(
    [ValidateRange(1, 10)][int]$TimingRepeats = 3,
    [switch]$Smoke,
    [switch]$SkipTests
)

$ErrorActionPreference = 'Stop'
$integrationRoot = $PSScriptRoot
$rCommand = Get-Command Rscript.exe -ErrorAction SilentlyContinue
$rExecutable = if ($rCommand) { $rCommand.Source } else { $null }
if (-not $rExecutable) {
    foreach ($registryPath in @('HKCU:\SOFTWARE\R-core\R', 'HKLM:\SOFTWARE\R-core\R')) {
        if (Test-Path -LiteralPath $registryPath) {
            $installPath = (Get-ItemProperty -LiteralPath $registryPath).InstallPath
            $candidate = Join-Path $installPath 'bin\Rscript.exe'
            if (Test-Path -LiteralPath $candidate) { $rExecutable = $candidate; break }
        }
    }
}
if (-not $rExecutable) { throw 'Rscript was not found. Follow the root README to install the existing dependencies.' }

$logRoot = Join-Path $integrationRoot 'logs\integration'
New-Item -ItemType Directory -Path $logRoot -Force | Out-Null
$runStamp = Get-Date -Format 'yyyyMMdd_HHmmss'
$previousLocale = $env:LC_ALL
$previousLanguage = $env:LANGUAGE
function Run-IntegrationStep([string]$Name, [string]$Script, [string[]]$Arguments) {
    $logPath = Join-Path $logRoot ($runStamp + '_' + $Name + '.log')
    Write-Host ("Running " + $Name)
    # Native stderr is logged, and success is decided by the actual exit code.
    $previousPreference = $ErrorActionPreference
    try {
        $ErrorActionPreference = 'Continue'
        & $rExecutable --vanilla --encoding=UTF-8 $Script @Arguments 2>&1 | Tee-Object -FilePath $logPath
        $processExit = $LASTEXITCODE
    } finally {
        $ErrorActionPreference = $previousPreference
    }
    if ($processExit -ne 0) { throw "$Name failed with exit code $processExit; inspect $logPath" }
}
try {
    $env:LC_ALL = 'English_United States.utf8'
    $env:LANGUAGE = 'en'
    & (Join-Path $integrationRoot 'experiments\validate_delayed3_provenance.ps1')
    if (-not $SkipTests) {
        Run-IntegrationStep 'integration_tests' (Join-Path $integrationRoot 'tests\test_integration.R') @()
    }
    $comparisonArguments = @("--timing-repeats=$TimingRepeats")
    if ($Smoke) { $comparisonArguments += '--smoke' }
    Run-IntegrationStep 'comparison' (Join-Path $integrationRoot 'experiments\run_integration_comparison.R') $comparisonArguments
    Run-IntegrationStep 'highres_timing' (Join-Path $integrationRoot 'experiments\benchmark_integration_timing.R') $comparisonArguments
    if (-not $Smoke) {
        Run-IntegrationStep 'validate_and_report' (Join-Path $integrationRoot 'experiments\summarize_integration_results.R') @()
    }
    & (Join-Path $integrationRoot 'experiments\validate_delayed3_provenance.ps1')
    Write-Host 'DELAYED_FAST_ALL_FINISHED'
} finally {
    $env:LC_ALL = $previousLocale
    $env:LANGUAGE = $previousLanguage
}
