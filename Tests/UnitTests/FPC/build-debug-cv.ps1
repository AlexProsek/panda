param(
    [Parameter(Mandatory = $true)][string]$Fpc,
    [Parameter(Mandatory = $true)][string]$LazarusDir,
    [Parameter(Mandatory = $true)][string]$OutputDir
)
$ErrorActionPreference = 'Stop'
$repoRoot = (Resolve-Path (Join-Path $PSScriptRoot '..\..\..')).Path
$OutputDir = [IO.Path]::GetFullPath($OutputDir)
New-Item -ItemType Directory -Force -Path $OutputDir | Out-Null

# FPC 3.2.2 cannot link DWARF for the full generic suite graph. Build that
# graph without debug information, then rebuild only the CV arithmetic units
# and runner with DWARF. Lazarus delegates Compile, Build and Run to this script.
$compilerArgs = @('-Mdelphiunicode', '-Scghi', '-Sa', '-Rintel', '-O-', '-gl',
    '-Px86_64', '-Twin64', '-WG', '-dLCL', '-dLCLwin32')
foreach ($unitDir in @('', 'Utils', 'Tests', 'Tests\UnitTests', 'Filters')) {
    $compilerArgs += '-Fu' + (Join-Path $repoRoot $unitDir)
}
foreach ($packageDir in @('components\fpcunit\lib\x86_64-win64\win32',
    'components\synedit\units\x86_64-win64\win32',
    'lcl\units\x86_64-win64\win32', 'lcl\units\x86_64-win64',
    'components\lazedit\lib\x86_64-win64',
    'components\freetype\lib\x86_64-win64',
    'components\lazutils\lib\x86_64-win64', 'packager\units\x86_64-win64')) {
    $compilerArgs += '-Fu' + (Join-Path $LazarusDir $packageDir)
}
$compilerArgs += @(('-Fi' + $repoRoot), ('-Fi' + $OutputDir),
    ('-Fu' + $PSScriptRoot), ('-Fu' + $OutputDir),
    ('-FU' + $OutputDir), ('-FE' + $OutputDir))

function Invoke-FpcStage([string]$Name, [string[]]$Options, [string]$Source) {
    $buildLog = Join-Path $OutputDir ($Name + '.log')
    Write-Output ('Building ' + $Name)
    $ErrorActionPreference = 'Continue'
    & $Fpc @compilerArgs @Options $Source *> $buildLog
    $buildExitCode = $LASTEXITCODE
    $ErrorActionPreference = 'Stop'
    if ($buildExitCode -ne 0) {
        Get-Content $buildLog
        exit $buildExitCode
    }
    Get-Content $buildLog -Tail 3
}

Push-Location $PSScriptRoot
try {
    $runner = Join-Path $PSScriptRoot 'fpcPandaTests.lpr'
    Invoke-FpcStage 'dependencies' @('-B', '-g-') $runner
    Invoke-FpcStage 'cvArithmetic' @('-g', '-gw3') (Join-Path $repoRoot 'panda.cvArithmetic.pas')
    Invoke-FpcStage 'cvArithmetic-tests' @('-g', '-gw3') (Join-Path $repoRoot 'Tests\UnitTests\panda.Tests.cvArithmetic.pas')
    Invoke-FpcStage 'runner' @('-g', '-gw3') $runner
} finally {
    Pop-Location
}
