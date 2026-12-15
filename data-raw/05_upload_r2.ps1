# 05_upload_r2.ps1 - Upload darts ITG parquets and model JSONs to Cloudflare R2 (inthegame-data/darts/*)
$ErrorActionPreference = "Stop"
if (-not $env:CLOUDFLARE_ACCOUNT_ID) {
    $env:CLOUDFLARE_ACCOUNT_ID = "293a12bb23f882f48029d3fe35c6ec5a"
}
$repoRoot = Split-Path -Parent $PSScriptRoot
$srcDir = Join-Path $repoRoot "data-raw\output\itg_r2"
$files = Get-ChildItem -Path $srcDir -Filter "*.parquet"
if ($files.Count -eq 0) {
    throw "No parquet files found in $srcDir"
}
Write-Host "Uploading $($files.Count) parquet files to R2 bucket inthegame-data/darts/..."
foreach ($f in $files) {
    $key = "inthegame-data/darts/$($f.Name)"
    Write-Host "  -> $key ($([math]::Round($f.Length / 1KB, 1)) KB)"
    wrangler r2 object put $key --file="$($f.FullName)" --content-type="application/vnd.apache.parquet" --cache-control="public, max-age=300" --remote
    if ($LASTEXITCODE -ne 0) {
        throw "wrangler r2 object put failed for $key (exit code $LASTEXITCODE)"
    }
}
$jsonFiles = Get-ChildItem -Path $srcDir -Filter "*.json"
if ($jsonFiles.Count -gt 0) {
    Write-Host "Uploading $($jsonFiles.Count) model JSON file(s) to R2 bucket inthegame-data/darts/..."
    foreach ($jf in $jsonFiles) {
        $key = "inthegame-data/darts/$($jf.Name)"
        Write-Host "  -> $key ($([math]::Round($jf.Length / 1KB, 1)) KB)"
        wrangler r2 object put $key --file="$($jf.FullName)" --content-type="application/json" --cache-control="public, max-age=300" --remote
        if ($LASTEXITCODE -ne 0) {
            throw "wrangler r2 object put failed for $key (exit code $LASTEXITCODE)"
        }
    }
}
$cacheDir = Join-Path $repoRoot "data-raw\cache"
$cacheFiles = @(
    "mastercaller_majors.parquet",
    "mastercaller_eurotour.parquet",
    "mastercaller_worldseries.parquet",
    "dc_matches_raw.parquet",
    "dc_pbp_legs.parquet",
    "dc_pbp_visits.parquet"
)
Write-Host "Syncing baseline DartConnect cache to inthegame-data/darts/_cache/ for GitHub Actions..."
foreach ($cf in $cacheFiles) {
    $full = Join-Path $cacheDir $cf
    if (Test-Path $full) {
        $key = "inthegame-data/darts/_cache/$cf"
        Write-Host "  -> $key ($([math]::Round((Get-Item $full).Length / 1KB, 1)) KB)"
        wrangler r2 object put $key --file="$full" --content-type="application/octet-stream" --remote
        if ($LASTEXITCODE -ne 0) {
            throw "wrangler r2 object put failed for $key (exit code $LASTEXITCODE)"
        }
    }
}
Write-Host "All darts parquets & baseline CI cache uploaded to Cloudflare R2!"
