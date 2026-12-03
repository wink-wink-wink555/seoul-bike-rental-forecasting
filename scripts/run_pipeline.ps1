param(
    [ValidateSet('full', 'smoke')][string]$Profile = 'full',
    [string]$RunId = '',
    [string]$Stages = 'all',
    [string]$ConfigDir = 'config',
    [string]$ArtifactsRoot = '',
    [switch]$NoCache
)

$ErrorActionPreference = 'Stop'
$root = Split-Path -Parent $PSScriptRoot
$rscript = (Get-Command Rscript.exe -ErrorAction Stop).Source
$runArgs = @((Join-Path $PSScriptRoot 'run_pipeline.R'), "--profile=$Profile",
             "--stages=$Stages", "--config-dir=$ConfigDir")
if ($RunId) { $runArgs += "--run-id=$RunId" }
if ($ArtifactsRoot) { $runArgs += "--artifacts-root=$ArtifactsRoot" }
if ($NoCache) { $runArgs += '--no-cache' }
Push-Location $root
try {
    & $rscript @runArgs
    if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE }
}
finally { Pop-Location }
