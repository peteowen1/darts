# 05_upload_r2.ps1 — Upload darts ITG parquets to Cloudflare R2 (inthegame-data/darts/*)
$ErrorActionPreference = "Stop"
if (-not $env:CLOUDFLARE_ACCOUNT_ID) {
    $env:CLOUDFLARE_ACCOUNT_ID = "293a12bb23f882f48029d3fe35c6ec5a"
}
$srcDir = "C:\dev\darts\data-raw\output\itg_r2"
$files = Get-ChildItem -Path $srcDir -Filter "*.parquet"
Write-Host "Uploading $($files.Count) parquet files to R2 bucket inthegame-data/darts/..."
foreach ($f in $files) {
    $key = "inthegame-data/darts/$($f.Name)"
    Write-Host "  -> $key ($([math]::Round($f.Length / 1KB, 1)) KB)"
    wrangler r2 object put $key --file="$($f.FullName)" --content-type="application/octet-stream" --remote
}
Write-Host "All darts parquets uploaded to Cloudflare R2!"
