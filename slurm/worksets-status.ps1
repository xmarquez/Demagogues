# Check Slurm and the workset run independently of the targets store.
[CmdletBinding()]
param(
    [ValidatePattern('^[0-9]+$')][string]$Job = '3899497',
    [ValidatePattern('^[a-zA-Z0-9._-]+$')][string]$Run = 'concept-worksets-20261220',
    [switch]$Fetch
)
$ErrorActionPreference = 'Stop'
if ($Run -in @('.','..')) { throw 'Supply a run folder name.' }
$RemoteHost = 'marquexa@raapoi.vuw.ac.nz'
$Base = "/nfs/scratch/marquexa/$Run"
$Command = @'
set -eu
cd __DIR__
date
sacct -j __JOB__ -nP -o JobID,State,ElapsedRaw,AllocCPUS,TotalCPU,MaxRSS
sstat -j __JOB__.batch -o JobID,AveCPU,MaxRSS 2>/dev/null || true
df -h .
printf 'Completed SOLR or archive exports (of 416) '
find raw -name '*.tsv.gz' | wc -l
if test -s state/progress.tsv; then
    printf 'Processed term-decades '
    tail -n+2 state/progress.tsv | wc -l
fi
if test -s state/early.csv; then
    printf '1700-1709 sample (distinct,raw,eligible,cached_before,cached_after,missing) '
    tail -n 1 state/early.csv
fi
for ledger in state/bench.tsv state/early.tsv state/added.tsv; do
    if test -f "$ledger"; then wc -l "$ledger"; fi
done
tail -n 8 logs/worksets-__JOB__.log
if test -f state/SYNC_PAUSED; then cat state/SYNC_PAUSED; fi
if test -f state/COMPLETE; then
    printf 'Final audit complete, unique volumes '
    cat state/COMPLETE
fi
'@
$Command = $Command.Replace('__DIR__',$Base).Replace('__JOB__',$Job).Replace("`r",'')
ssh -n -o BatchMode=yes -o ConnectTimeout=10 $RemoteHost $Command
if ($LASTEXITCODE -ne 0) { throw 'Status query failed. Check SSH and the VPN.' }
if ($Fetch) {
    $Destination = Join-Path (Split-Path -Parent $PSScriptRoot) "exports/$Run"
    foreach ($Sub in @('raw','lists','state')) {
        $Folder = Join-Path $Destination $Sub
        New-Item -ItemType Directory -Path $Folder -Force | Out-Null
        $Pattern = if ($Sub -eq 'state') { 'progress.tsv' } else { '*.tsv.gz' }
        # Use a temporary folder so an interrupted transfer never replaces a good table.
        $Temp = New-Item -ItemType Directory -Path (Join-Path $Folder ([guid]::NewGuid().ToString()))
        scp -q -o BatchMode=yes -o ConnectTimeout=10 "${RemoteHost}:$Base/$Sub/$Pattern" "$($Temp.FullName)/"
        if ($LASTEXITCODE -ne 0) { throw "Checkpoint fetch failed for $Sub" }
        Get-ChildItem -LiteralPath $Temp.FullName -File | ForEach-Object {
            Move-Item -LiteralPath $_.FullName -Destination (Join-Path $Folder $_.Name) -Force
        }
        # Dropbox can briefly hold the empty directory open after the move.
        try { [IO.Directory]::Delete($Temp.FullName, $false) }
        catch [IO.IOException] { Write-Verbose "Empty staging directory still open: $($Temp.FullName)" }
    }
    Write-Output "Snapshot in $Destination"
}
