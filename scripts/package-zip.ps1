<#
.SYNOPSIS
  Hizardry ポータブル配布版 (Windows x64 ZIP) をビルド・生成するスクリプト

.DESCRIPTION
  以下を 1 つの軽量ポータブルフォルダ (dist\Hizardry\) および ZIP (dist\Hizardry-win64.zip) にまとめます:
    - Hizardry.exe               (ゲーム本体 / 極小 19KB WebView2 殻)
    - Hizardry-Editor.exe        (シナリオエディタ直起動 / 同一 19KB WebView2 殻)
    - Hizardry-LiveViewer.exe    (MCP ライブビューワー直起動 / 同一 19KB WebView2 殻)
    - Hizardry-CUI.bat           (CUI 版直起動ショートカット)
    - bin\hizardry-core.exe      (Haskell 統合バイナリ: --web / --live / --cui / --mcp)
    - bin\web\public\            (ゲームGUI + エディタ + ライブビューワーの静的フロントエンド)
    - res\                       (標準 RTP 素材: 背景 101-108 / 宝箱 1-2 / BGM / SE / テクスチャ)
    - scenarios\                 (シナリオパック群 ※ .hizardry-editor 履歴を除く)
    - ai_config.example.json     (AI 設定サンプル)
  ※ savedata\ や ai_config.json は含めないため、将来のバージョンアップ上書き解凍でもユーザーデータが消えません。

.EXAMPLE
  .\scripts\package-zip.ps1
  .\scripts\package-zip.ps1 -SkipFrontend
  .\scripts\package-zip.ps1 -IncludeAllPictures
#>
[CmdletBinding()]
param(
  [switch]$SkipHaskellBuild,
  [switch]$SkipFrontend,
  [switch]$IncludeAllPictures,
  [string]$OutDir = "dist"
)

$ErrorActionPreference = "Stop"
chcp 65001 | Out-Null
try {
  [Console]::OutputEncoding = [System.Text.Encoding]::UTF8
  $OutputEncoding = [System.Text.Encoding]::UTF8
} catch {}

$repoRoot = Split-Path -Parent $PSScriptRoot
Push-Location $repoRoot
$sw = [System.Diagnostics.Stopwatch]::StartNew()

try {
  # 1. Editor frontend build (optional)
  if (-not $SkipFrontend) {
    Write-Host "[1/5] Building editor frontend (editor/ -> web/public/editor/)..." -ForegroundColor Cyan
    & npm.cmd --prefix editor run build
    if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE }
  }

  # 2. Unified Haskell core binary (hizardry-web) — ALWAYS Release (-O1) for smooth runtime speed!
  if (-not $SkipHaskellBuild) {
    Write-Host "[2/5] Building Haskell unified core (hizardry-web, Release -O1)..." -ForegroundColor Cyan
    & stack build --ghc-options=-j2 hizardry-web:exe:hizardry-web
    if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE }
  }

  $exeCandidates = @()
  if (Test-Path ".stack-work\install") {
    $exeCandidates += Get-ChildItem ".stack-work\install" -Recurse -Filter "hizardry-web.exe" -ErrorAction SilentlyContinue
  }
  if (Test-Path "packages\hizardry-web\.stack-work\dist") {
    $exeCandidates += Get-ChildItem "packages\hizardry-web\.stack-work\dist" -Recurse -Filter "hizardry-web.exe" -ErrorAction SilentlyContinue
  }
  $webExe = ($exeCandidates | Sort-Object LastWriteTime -Descending | Select-Object -First 1).FullName
  if (-not $webExe) { throw "hizardry-web.exe not found under .stack-work" }

  # 3. Ultra-thin WebView2 Desktop Shell (desktop/Hizardry.Desktop.csproj)
  Write-Host "[3/5] Building WebView2 desktop shell (desktop/)..." -ForegroundColor Cyan
  & dotnet build "desktop\Hizardry.Desktop.csproj" -c Release -p:PlatformTarget=x64
  if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE }
  $desktopOut = Join-Path $repoRoot "desktop\bin\Release"

  # 4. Assemble portable directory dist\Hizardry\
  Write-Host "[4/5] Assembling portable package..." -ForegroundColor Cyan
  $distBase = Join-Path $repoRoot $OutDir
  $pkgDir   = Join-Path $distBase "Hizardry"
  $zipPath  = Join-Path $distBase "Hizardry-win64.zip"

  if (Test-Path $pkgDir) {
    $runningInPkg = Get-Process | Where-Object {
      $_.Path -and $_.Path.StartsWith($pkgDir, [System.StringComparison]::OrdinalIgnoreCase)
    } -ErrorAction SilentlyContinue
    if ($runningInPkg) {
      $names = ($runningInPkg | ForEach-Object { "$($_.ProcessName) (PID $($_.Id))" }) -join ", "
      throw "出力先フォルダ内のアプリが起動中のため上書きできません: $names`n開いている Hizardry ウィンドウを閉じてから再実行してください。"
    }
    Get-ChildItem $pkgDir -Force | Remove-Item -Recurse -Force
  } else {
    New-Item -ItemType Directory -Force -Path $pkgDir | Out-Null
  }
  New-Item -ItemType Directory -Force -Path (Join-Path $pkgDir "bin\web") | Out-Null

  # Copy desktop shell (19 KB exe reused for Game / Editor / LiveViewer via filename dispatch + WebView2 DLLs)
  $desktopExeSrc = Join-Path $desktopOut "Hizardry.exe"
  $desktopCfgSrc = Join-Path $desktopOut "Hizardry.exe.config"
  foreach ($exeName in @("Hizardry.exe", "Hizardry-Editor.exe", "Hizardry-LiveViewer.exe")) {
    Copy-Item $desktopExeSrc (Join-Path $pkgDir $exeName) -Force
    if (Test-Path $desktopCfgSrc) {
      Copy-Item $desktopCfgSrc (Join-Path $pkgDir ($exeName + ".config")) -Force
    }
  }
  foreach ($dll in @("Microsoft.Web.WebView2.Core.dll", "Microsoft.Web.WebView2.WinForms.dll")) {
    $p = Join-Path $desktopOut $dll
    if (Test-Path $p) { Copy-Item $p $pkgDir -Force }
  }
  $wvLoader = Join-Path $desktopOut "runtimes\win-x64\native\WebView2Loader.dll"
  if (Test-Path $wvLoader) {
    Copy-Item $wvLoader $pkgDir -Force
  } elseif (Test-Path (Join-Path $desktopOut "WebView2Loader.dll")) {
    Copy-Item (Join-Path $desktopOut "WebView2Loader.dll") $pkgDir -Force
  }

  # Copy unified Haskell core binary and strip debug symbols if strip.exe is available
  $coreDst = Join-Path $pkgDir "bin\hizardry-core.exe"
  Copy-Item $webExe $coreDst -Force
  $rawMb = [math]::Round((Get-Item $coreDst).Length / 1MB, 1)
  $stripExe = $null
  $ghcCmd = & stack exec -- which strip 2>$null
  if ($ghcCmd -and (Test-Path $ghcCmd)) { $stripExe = $ghcCmd }
  if (-not $stripExe) {
    $cand = Get-ChildItem "$env:LOCALAPPDATA\Programs\stack" -Recurse -Filter "strip.exe" -ErrorAction SilentlyContinue | Select-Object -First 1
    if ($cand) { $stripExe = $cand.FullName }
  }
  if ($stripExe) {
    Write-Host "  Stripping debug symbols via $stripExe..." -ForegroundColor DarkGray
    & $stripExe --strip-unneeded $coreDst
  }
  $strippedMb = [math]::Round((Get-Item $coreDst).Length / 1MB, 1)
  Write-Host ("  bin\hizardry-core.exe: {0} MB -> {1} MB (stripped)" -f $rawMb, $strippedMb) -ForegroundColor DarkGray

  # Copy static web frontend (web/public/ -> bin/web/public/)
  Copy-Item (Join-Path $repoRoot "web\public") (Join-Path $pkgDir "bin\web\public") -Recurse -Force

  # Copy res/ (RTP assets)
  $resDst = Join-Path $pkgDir "res"
  New-Item -ItemType Directory -Force -Path $resDst | Out-Null
  foreach ($sub in @("bgm", "se", "textures")) {
    $src = Join-Path $repoRoot "res\$sub"
    if (Test-Path $src) { Copy-Item $src (Join-Path $resDst $sub) -Recurse -Force }
  }
  if (Test-Path (Join-Path $repoRoot "res\logo.png")) {
    Copy-Item (Join-Path $repoRoot "res\logo.png") $resDst -Force
  }
  $picDst = Join-Path $resDst "pictures"
  New-Item -ItemType Directory -Force -Path $picDst | Out-Null
  if ($IncludeAllPictures) {
    Copy-Item (Join-Path $repoRoot "res\pictures\*") $picDst -Force
  } else {
    # Ship only redistributable engine built-in pictures & AA (0, 1, 2, 51, 101..108)
    Get-ChildItem (Join-Path $repoRoot "res\pictures") -File | Where-Object {
      $_.Name -match "^(0|1|2|51|10[1-8])\.(png|jpg|jpeg|webp|txt)$"
    } | ForEach-Object { Copy-Item $_.FullName $picDst -Force }
  }

  # Copy scenarios/ (excluding .hizardry-editor history dotfiles)
  $scDst = Join-Path $pkgDir "scenarios"
  New-Item -ItemType Directory -Force -Path $scDst | Out-Null
  Get-ChildItem (Join-Path $repoRoot "scenarios") | ForEach-Object {
    if ($_.PSIsContainer) {
      $targetSc = Join-Path $scDst $_.Name
      Copy-Item $_.FullName $targetSc -Recurse -Force
      $histDir = Join-Path $targetSc ".hizardry-editor"
      if (Test-Path $histDir) { Remove-Item -Recurse -Force $histDir }
    } elseif ($_.Extension -ieq ".hizpack") {
      Copy-Item $_.FullName $scDst -Force
    }
  }

  # Copy config templates & audience-specific docs
  foreach ($f in @("ai_config.example.json", "README.md")) {
    $p = Join-Path $repoRoot $f
    if (Test-Path $p) { Copy-Item $p $pkgDir -Force }
  }
  if (Test-Path (Join-Path $repoRoot "ai_configs")) {
    Copy-Item (Join-Path $repoRoot "ai_configs") (Join-Path $pkgDir "ai_configs") -Recurse -Force
  }
  $docsDst = Join-Path $pkgDir "docs"
  New-Item -ItemType Directory -Force -Path $docsDst | Out-Null
  foreach ($df in @("PLAYER_GUIDE.md", "SCENARIO_AUTHORING.md", "MCP_GUIDE.md")) {
    $dp = Join-Path $repoRoot ("docs\" + $df)
    if (Test-Path $dp) { Copy-Item $dp $docsDst -Force }
  }

  # Create convenient CUI launcher .bat (Editor & LiveViewer now ship as native .exe!)
  $utf8NoBom = New-Object System.Text.UTF8Encoding($false)
  [System.IO.File]::WriteAllText(
    (Join-Path $pkgDir "Hizardry-CUI.bat"),
    "@echo off`r`nchcp 65001 >nul`r`ncd /d `"%~dp0`"`r`n`"%~dp0bin\hizardry-core.exe`" --cui %*`r`npause`r`n",
    $utf8NoBom
  )

  # 5. Compress to ZIP
  Write-Host "[5/5] Creating portable ZIP archive..." -ForegroundColor Cyan
  if (Test-Path $zipPath) { Remove-Item -Force $zipPath }
  Compress-Archive -Path $pkgDir -DestinationPath $zipPath -CompressionLevel Optimal

  $zipMb = [math]::Round((Get-Item $zipPath).Length / 1MB, 2)
  $sw.Stop()
  Write-Host ""
  Write-Host ("Done in {0:N1}s!" -f $sw.Elapsed.TotalSeconds) -ForegroundColor Green
  Write-Host ("  Folder : {0}" -f $pkgDir) -ForegroundColor White
  Write-Host ("  ZIP    : {0} ({1} MB)" -f $zipPath, $zipMb) -ForegroundColor White
} finally {
  Pop-Location
}
