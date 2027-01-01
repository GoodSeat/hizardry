<#
.SYNOPSIS
  hizardry レイヤー別ビルド・テスト用ラッパースクリプト

.DESCRIPTION
  最適化フラグ不一致による全再ビルドやテスト実行遅延を防ぐため、既定で -O1（通常最適化）＋
  控えめな並列度（-j2）に統一し、必要なレイヤーだけを選択してビルド・テストできます。

.EXAMPLE
  .\scripts\build.ps1 game
  .\scripts\build.ps1 mcp
  .\scripts\build.ps1 editor
  .\scripts\build.ps1 web
  .\scripts\build.ps1 all
  .\scripts\build.ps1 game -Test
  .\scripts\build.ps1 game -Test -Match "Formula"
  .\scripts\build.ps1 editor -Test -Frontend
#>
[CmdletBinding()]
param(
  [Parameter(Position = 0)]
  [ValidateSet("game", "mcp", "editor", "web", "all")]
  [string]$Target = "game",

  [switch]$Fast,
  [switch]$Release,
  [switch]$Test,
  [switch]$Doctest,
  [switch]$Frontend,
  [int]$Jobs = 2,
  [string]$Match = ""
)

$ErrorActionPreference = "Stop"

# Windows PowerShell 向け UTF-8 出力設定
chcp 65001 | Out-Null
try {
  [Console]::OutputEncoding = [System.Text.Encoding]::UTF8
  $OutputEncoding = [System.Text.Encoding]::UTF8
} catch {}

$repoRoot = Split-Path -Parent $PSScriptRoot
Push-Location $repoRoot
$sw = [System.Diagnostics.Stopwatch]::StartNew()

try {
  if ($Frontend) {
    Write-Host "[hizardry] Building editor frontend (editor/)..." -ForegroundColor Cyan
    & npm.cmd --prefix editor run build
    if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE }
  }

  $stackArgs = @()
  if ($Test) {
    $stackArgs += "test"
  } else {
    $stackArgs += "build"
  }

  if ($Fast -and (-not $Release)) {
    $stackArgs += "--fast"
  }
  $stackArgs += ("--ghc-options=-j{0}" -f [Math]::Max(1, $Jobs))

  if ($Test) {
    switch ($Target) {
      "game" {
        $stackArgs += "hizardry-tests:test:hizardry-test"
        if ($Doctest) { $stackArgs += "hizardry-tests:test:hizardry-doctest" }
      }
      "mcp" {
        $stackArgs += "hizardry-mcp:test:hizardry-mcp-test"
      }
      "editor" {
        $stackArgs += "hizardry-editor:test:hizardry-editor-test"
      }
      "all" {
        $stackArgs += "hizardry-tests:test:hizardry-test"
        $stackArgs += "hizardry-mcp:test:hizardry-mcp-test"
        $stackArgs += "hizardry-editor:test:hizardry-editor-test"
        if ($Doctest) { $stackArgs += "hizardry-tests:test:hizardry-doctest" }
      }
    }
    if ($Match -ne "") {
      $stackArgs += "--test-arguments"
      $stackArgs += "-m `"$Match`""
    }
  } else {
    switch ($Target) {
      "game" {
        $stackArgs += "hizardry:exe:hizardry-exe"
      }
      "mcp" {
        $stackArgs += "hizardry:exe:hizardry-exe"
        $stackArgs += "hizardry-mcp:exe:hizardry-mcp"
      }
      "editor" {
        $stackArgs += "hizardry-editor:lib"
      }
      "web" {
        $stackArgs += "hizardry-web:exe:hizardry-web"
      }
      "all" {
        $stackArgs += "hizardry:exe:hizardry-exe"
        $stackArgs += "hizardry-mcp:exe:hizardry-mcp"
        $stackArgs += "hizardry-web:exe:hizardry-web"
      }
    }
  }

  $modeLabel = if ($Fast -and (-not $Release)) { "Fast (-O0)" } else { "Optimized (-O1)" }
  $actionLabel = if ($Test) { "Test" } else { "Build" }
  Write-Host "[hizardry] $actionLabel target='$Target' ($modeLabel, -j$Jobs)" -ForegroundColor Cyan
  Write-Host "  > stack $($stackArgs -join ' ')" -ForegroundColor DarkGray

  & stack @stackArgs
  if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE }

  $sw.Stop()
  Write-Host ("[hizardry] Done in {0:N1}s" -f $sw.Elapsed.TotalSeconds) -ForegroundColor Green
} finally {
  Pop-Location
}
