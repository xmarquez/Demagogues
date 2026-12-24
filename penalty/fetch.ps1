# Copy the finished fits from Rapoi into exports/penalty-20261222 (private, ignored by git).
$ErrorActionPreference = "Stop"
$Root = Join-Path $PSScriptRoot "../exports/penalty-20261222"
New-Item -ItemType Directory -Force -Path $Root | Out-Null
$Remote = "/nfs/scratch/marquexa/penalty-check-20261222"
ssh -n raapoi.vuw.ac.nz "cd $Remote && tar --exclude=*.part -cf results.tar results state/jobs && sha256sum results.tar > results.sha256"
if ($LASTEXITCODE) {throw "Could not pack the results"}
scp -q "raapoi.vuw.ac.nz:$Remote/results.tar" "raapoi.vuw.ac.nz:$Remote/results.sha256" $Root
if ($LASTEXITCODE) {throw "Transfer failed"}
$Want = (Get-Content -LiteralPath (Join-Path $Root "results.sha256") -TotalCount 1).Split(" ")[0]
$Tar = Join-Path $Root "results.tar"
if ((Get-FileHash -LiteralPath $Tar).Hash -ne $Want) {throw "Checksum mismatch"}
Push-Location $Root
tar -xf results.tar
Pop-Location
if ($LASTEXITCODE) {throw "Extraction failed"}
Write-Output "Verified $((Get-ChildItem (Join-Path $Root 'results') -Filter *.rds).Count) result files"
