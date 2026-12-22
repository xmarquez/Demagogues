# Copy the finished refits from Rapoi into exports/v6-refit-20261222 (private, ignored by git).
$ErrorActionPreference = "Stop"
$Root = Join-Path $PSScriptRoot "../exports/v6-refit-20261222"
New-Item -ItemType Directory -Force -Path $Root | Out-Null
$Server = "marquexa@raapoi.vuw.ac.nz"
$Remote = "/nfs/scratch/marquexa/shared-refit-20261222"
ssh -n $Server "cd $Remote && tar --exclude=*.part -cf results.tar results state/jobs && sha256sum results.tar > results.sha256"
if ($LASTEXITCODE) {throw "Could not pack the results"}
scp -q "${Server}:$Remote/results.tar" "${Server}:$Remote/results.sha256" $Root
if ($LASTEXITCODE) {throw "Transfer failed"}
$Want = (Get-Content -LiteralPath (Join-Path $Root "results.sha256") -TotalCount 1).Split(" ")[0]
$Tar = Join-Path $Root "results.tar"
if ((Get-FileHash -LiteralPath $Tar).Hash -ne $Want) {throw "Checksum mismatch"}
Push-Location $Root
tar -xf results.tar
$Code = $LASTEXITCODE
Pop-Location
if ($Code) {throw "Extraction failed"}
Write-Output "Verified $((Get-ChildItem (Join-Path $Root 'results') -Filter 'refit-*.rds').Count) of 90 refits"
