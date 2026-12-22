[CmdletBinding()]
param([Parameter(Mandatory)][ValidatePattern('^[a-z0-9]+$')][string]$Archive)
$ErrorActionPreference = "Stop"
$Root = Join-Path $PSScriptRoot "../exports/v6-20261222"
if (!(Test-Path -LiteralPath $Root)) {New-Item -ItemType Directory -Path $Root | Out-Null}
$Server = "marquexa@raapoi.vuw.ac.nz:/nfs/scratch/marquexa/shared-pilot-20261222"
$Path = Join-Path $Root "$Archive.tar.gz"
$Check = Join-Path $Root "$Archive.sha256"
scp -q "$Server/$Archive.sha256" $Check
if ($LASTEXITCODE) {throw "Archive is not ready"}
$Digest = (Get-Content -LiteralPath $Check -TotalCount 1).Split(" ")[0]
if ($Digest -notmatch '^[a-fA-F0-9]{64}$') {throw "Invalid SHA-256"}
if (!(Test-Path -LiteralPath $Path)) {
    scp -q "$Server/$Archive.tar.gz" "$Path.part"
    if ($LASTEXITCODE) {throw "Transfer failed"}
    if ((Get-FileHash -LiteralPath "$Path.part").Hash -ne $Digest) {throw "Download mismatch"}
    Move-Item -LiteralPath "$Path.part" -Destination $Path
}
if ((Get-FileHash -LiteralPath $Path).Hash -ne $Digest) {throw "Archive mismatch"}
$Entries = @(tar -tzf $Path)
if ($LASTEXITCODE -or $Entries.Count -eq 0) {throw "Unreadable archive"}
foreach ($Entry in $Entries) {
    if ($Entry -notmatch '^(design|results|lists|state)/[A-Za-z0-9_./-]*$' -or $Entry.Contains('..')) {
        throw "Unexpected archive entry"
    }
}
tar -xkf $Path -C $Root
if ($LASTEXITCODE) {throw "Extraction failed. Check for pre-existing files."}
Write-Output "Verified $Archive ($Digest)"
