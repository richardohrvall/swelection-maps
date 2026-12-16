param(
  [Parameter(Mandatory = $true)][string]$Directory,
  [Parameter(Mandatory = $true)][string]$QgisProcess,
  [Parameter(Mandatory = $true)][string[]]$Profiles
)
$ErrorActionPreference = 'Stop'
$directoryPath = (Resolve-Path -LiteralPath $Directory).Path
$env:QT_QPA_PLATFORM = 'offscreen'
foreach ($profile in $Profiles) {
  $input = Join-Path $directoryPath "$profile.gpkg"
  $edges = Join-Path $directoryPath "${profile}_qgis_edges.gpkg"
  $report = Join-Path $directoryPath "${profile}_qgis.json"
  if (!(Test-Path -LiteralPath $input)) { throw "Missing $input" }
  if ((Test-Path -LiteralPath $edges) -or (Test-Path -LiteralPath $report)) {
    throw "Existing validation outputs for $profile"
  }
  $parameters = @{ inputs = @{
    INPUT = "$input|layername=$profile"
    GAP_WIDTH = 0
    INVALID_EDGES = $edges
  }} | ConvertTo-Json -Compress
  $result = $parameters | & $QgisProcess --skip-loading-plugins run native:coveragevalidate -
  if ($LASTEXITCODE -ne 0) { throw "QGIS failed for $profile with exit code $LASTEXITCODE" }
  $result | Set-Content -Encoding utf8 -LiteralPath $report
  $parsed = ($result -join "`n") | ConvertFrom-Json
  [pscustomobject]@{ Profile = $profile; IsValid = $parsed.results.IS_VALID }
}
