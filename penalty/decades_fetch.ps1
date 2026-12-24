# Copy the finished fits from Rapoi into exports/transfer-20261222 (private, ignored by git).
$ErrorActionPreference = "Stop"
$Root = Join-Path $PSScriptRoot "../exports/transfer-20261222"
New-Item -ItemType Directory -Force -Path $Root | Out-Null
$Remote = "/nfs/scratch/marquexa/transfer-check-20261222"
ssh -n raapoi.vuw.ac.nz "cd $Remote && tar --exclude=*.part -cf results.tar results state && sha256sum results.tar > results.sha256"
if ($LASTEXITCODE) {throw "Could not pack the results"}
scp -q "raapoi.vuw.ac.nz:$Remote/results.tar" "raapoi.vuw.ac.nz:$Remote/results.sha256" $Root
if ($LASTEXITCODE) {throw "Transfer failed"}
$Want = (Get-Content -LiteralPath (Join-Path $Root "results.sha256") -TotalCount 1).Split(" ")[0]
if ((Get-FileHash -LiteralPath (Join-Path $Root "results.tar")).Hash -ne $Want) {throw "Checksum mismatch"}
Push-Location $Root
tar -xf results.tar
$Code = $LASTEXITCODE
Pop-Location
if ($Code) {throw "Extraction failed"}
Write-Output "Verified $((Get-ChildItem (Join-Path $Root 'results') -Filter *.rds).Count) result files"
