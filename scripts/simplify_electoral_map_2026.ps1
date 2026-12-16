param(
  [Parameter(Mandatory = $true)][string]$Directory,
  [Parameter(Mandatory = $true)][string]$QgisProcess,
  [Parameter(Mandatory = $true)][ValidateSet('map_regional','map_national')][string]$Profile
)
$ErrorActionPreference = 'Stop'
$directoryPath = (Resolve-Path -LiteralPath $Directory).Path
$env:QT_QPA_PLATFORM = 'offscreen'
$input = Join-Path $directoryPath "$Profile.gpkg"
$trialName = "${Profile}_simplified"
$output = Join-Path $directoryPath "$trialName.gpkg"
$report = Join-Path $directoryPath "${trialName}_operation.json"
$tolerance = if ($Profile -eq 'map_regional') { 25 } else { 75 }
if (!(Test-Path -LiteralPath $input)) { throw "Missing $input" }
if ((Test-Path -LiteralPath $output) -or (Test-Path -LiteralPath $report)) {
  throw "Existing trial for $Profile"
}
$parameters = @{ inputs = @{
  INPUT = "$input|layername=$Profile"
  TOLERANCE = $tolerance
  PRESERVE_BOUNDARY = $true
  OUTPUT = $output
}} | ConvertTo-Json -Compress
$result = $parameters | & $QgisProcess --skip-loading-plugins run native:coveragesimplify -
if ($LASTEXITCODE -ne 0) { throw "QGIS simplification failed for $Profile with exit code $LASTEXITCODE" }
$result | Set-Content -Encoding utf8 -LiteralPath $report
& (Join-Path $PSScriptRoot 'check_written_electoral_edges_2026.ps1') -Directory $Directory -QgisProcess $QgisProcess -Profiles $trialName
