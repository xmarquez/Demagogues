# Run from the repository root after all tasks complete.
param([string]$Dir = 'shared-turns-20261222')
$ErrorActionPreference = 'Stop'
if ($Dir -notmatch '^shared-turns-[0-9A-Za-z-]+$') {throw 'Invalid run name'}
$Server = 'marquexa@raapoi.vuw.ac.nz'
$Remote = "/nfs/scratch/marquexa/$Dir"
$Local = Join-Path $PSScriptRoot '../exports/shared-turns'
if (Test-Path (Join-Path $Local 'results')) { throw 'Already collected' }
$Check = @'
set -eu
umask 077
sha256sum -c --quiet frozen.sha256
for year in 1900 1910 1920 1930 1940 1950; do
  for draw in 1 2 3 4 5; do test -s results/$year-$draw.rds; done
done
test $(ls results | wc -l) = 30
ids=$(cut -d ' ' -f2 jobs | paste -sd, -)
sacct -nP -j "$ids" --format=JobID,JobName,State,ElapsedRaw,AllocCPUS,TotalCPU,MaxRSS > usage.txt
test $(grep -c '|sb-turns|COMPLETED|' usage.txt) = 15
test ! -e refits.tar
tar -cf refits.tar results/*.rds usage.txt frozen.sha256 jobs
sha256sum refits.tar > refits.sha256
'@
$Check = $Check.Replace("`r",'')
$Check | ssh -o BatchMode=yes $Server "cd $Remote || exit 1; tr -d '\r' | bash -e"
if ($LASTEXITCODE) {throw 'Archive not ready'}
scp -q "${Server}:$Remote/refits.tar" "${Server}:$Remote/refits.sha256" $Local
if ($LASTEXITCODE) {throw 'Transfer failed'}
$Tar = Join-Path $Local 'refits.tar'
$Expected = (Get-Content (Join-Path $Local 'refits.sha256') -TotalCount 1).Split(' ')[0]
if ((Get-FileHash -LiteralPath $Tar -Algorithm SHA256).Hash -ne $Expected) { throw 'Checksum mismatch' }
$Files = @(tar -tf $Tar)
if ($LASTEXITCODE -or $Files.Count -ne 33) { throw 'Incorrect archive size' }
foreach ($File in $Files) {
  if ($File -notmatch '^(results/19[0-5]0-[1-5]\.rds|usage\.txt|frozen\.sha256|jobs)$') { throw 'Unexpected member' }
}
tar -xkf $Tar -C $Local
if ($LASTEXITCODE) { throw 'Extraction failed' }
Write-Output 'Verified 30 draw files and the run records.'
