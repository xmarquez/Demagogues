param([Parameter(Mandatory)][ValidateSet("pilot","design","extended","verified")][string]$Part)
$ErrorActionPreference = 'Stop'
$Server = 'marquexa@raapoi.vuw.ac.nz'
$Remote = '/nfs/scratch/marquexa/shared20-20261222'
$Root = Join-Path $PSScriptRoot '../exports/shared20-20261222'
New-Item -ItemType Directory -Force -Path $Root | Out-Null
$Build = if ($Part -eq 'verified') {'bash shared20/verified.sh'} else {"bash shared20/archive.sh $Part"}
ssh -n $Server "cd $Remote || exit 1; $Build"
if ($LASTEXITCODE) {throw 'Archive not ready'}
scp -q "${Server}:$Remote/$Part.tar" "${Server}:$Remote/$Part.sha256" $Root
if ($LASTEXITCODE) {throw 'Transfer failed'}
$Tar = Join-Path $Root "$Part.tar"
$Digest = (Get-Content -LiteralPath (Join-Path $Root "$Part.sha256") -TotalCount 1).Split(' ')[0]
if ((Get-FileHash -LiteralPath $Tar).Hash -ne $Digest) {throw 'Checksum mismatch'}
$Files = @(tar -tf $Tar)
if ($LASTEXITCODE -or !$Files.Count) {throw 'Bad archive'}
foreach ($File in $Files) {
    if ($File -notmatch '^(design|results|state|verified)/[A-Za-z0-9_./-]+$' -or $File.Contains('..')) {throw 'Unexpected member'}
}
tar -xkf $Tar -C $Root
if ($LASTEXITCODE) {throw 'Extraction failed'}
Write-Output "Verified $($Files.Count) files in $Part"
