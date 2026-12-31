<#
.SYNOPSIS
  hizardry 3段構成ビルド・テスト用ラッパースクリプト

.DESCRIPTION
  開発時のコンパイル時間を短縮するため、既定で --fast (-O0) + 並列ビルド (-j) を使用し、
  必要なレイヤー（ゲーム本体のみ / ゲーム+MCP / エディタのみ / すべて）だけを選択してビルドできます。

.EXAMPLE
  .\scripts\build.ps1 game
  .\scripts\build.ps1 mcp
  .\scripts\build.ps1 editor
  .\scripts\build.ps1 all
  .\scripts\build.ps1 game -Test
  .\scripts\build.ps1 game -Test -Match "Formula"
  .\scripts\build.ps1 editor -Test -Frontend
  .\scripts\build.ps1 all -Release
#>
[CmdletBinding()]
param(
  [Parameter(Position = 0)]
  [ValidateSet("game", "mcp", "editor", "web", "all")]
  [string]$Target = "game",

  [switch]$Release,
  [switch]$Test,
  [switch]$Doctest,
  [switch]$Frontend,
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

  if (-not $Release) {
    $stackArgs += "--fast"
  }
  $stackArgs += "--ghc-options=-j"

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
        $stackArgs += "hizardry-editor:exe:hizardry-editor"
      }
      "web" {
        $stackArgs += "hizardry-web:exe:hizardry-web"
      }
      "all" {
        $stackArgs += "hizardry:exe:hizardry-exe"
        $stackArgs += "hizardry-mcp:exe:hizardry-mcp"
        $stackArgs += "hizardry-editor:exe:hizardry-editor"
        $stackArgs += "hizardry-web:exe:hizardry-web"
      }
    }
  }

  $modeLabel = if ($Release) { "Release (-O1)" } else { "Fast Dev (-O0)" }
  $actionLabel = if ($Test) { "Test" } else { "Build" }
  Write-Host "[hizardry] $actionLabel target='$Target' ($modeLabel)" -ForegroundColor Cyan
  Write-Host "  > stack $($stackArgs -join ' ')" -ForegroundColor DarkGray

  & stack @stackArgs
  if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE }

  $sw.Stop()
  Write-Host ("[hizardry] Done in {0:N1}s" -f $sw.Elapsed.TotalSeconds) -ForegroundColor Green
} finally {
  Pop-Location
}
