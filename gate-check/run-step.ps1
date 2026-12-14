# 单条车道：按 -Kind 依次跑步骤，每步打印 STEP_EXIT，全零才退出 0
param(
    [string]$Root = (Split-Path -Parent $PSScriptRoot),
    [Parameter(Mandatory)][ValidateSet('build', 'cargo', 'stack', 'comments')][string]$Kind,
    [switch]$NoLint
)
$ErrorActionPreference = 'Continue'
# GHC / stack 的诊断带圆点等非 ASCII 字符，输出统一按 UTF-8，免得写管道时炸编码
$env:GHC_CHARENC = 'UTF-8'
try { [Console]::OutputEncoding = [System.Text.Encoding]::UTF8 } catch { }
$OutputEncoding = [System.Text.Encoding]::UTF8
$codes = @()

# 跑一个步骤：切目录、输出原样透传、记录退出码
function Invoke-Step([string]$Label, [string]$Dir, [string[]]$Argv) {
    Write-Host "=== $Label ==="
    $code = 1
    try {
        Push-Location -LiteralPath $Dir -ErrorAction Stop
        try {
            $exe = $Argv[0]
            $rest = @($Argv | Select-Object -Skip 1)
            & $exe @rest
            $code = $LASTEXITCODE
        }
        finally { Pop-Location }
    }
    catch {
        Write-Host "--- $Label raised: $_"
    }
    Write-Host "--- $Label exit $code"
    "STEP_EXIT $Label $code"
    $script:codes += $code
}

$storage = Join-Path $Root 'chusql-core\storage'
switch ($Kind) {
    'build' {
        Invoke-Step 'cargo-build' $storage @('cargo', 'build', '--release')
    }
    'cargo' {
        Invoke-Step 'cargo-test' $storage @('cargo', 'test', '--release')
        if (-not $NoLint) {
            Invoke-Step 'cargo-clippy' $storage @('cargo', 'clippy', '--all-targets', '--', '-D', 'warnings')
        }
    }
    'stack' {
        # CLI 的 Stack 项目包含全部本地包，共用一次构建计划。
        Invoke-Step 'stack-test' (Join-Path $Root 'chusql-cli') @(
            'stack', 'test', 'chusql-core-engine', 'chusql-server', 'chusql-cli', 'chusql-bootstrap',
            '--fast', '--jobs', '1', '--keep-going', '--rerun-tests'
        )
    }
    'comments' {
        $check = Join-Path $PSScriptRoot 'comment-check.ps1'
        $purity = Join-Path $PSScriptRoot 'comment-purity.ps1'
        Invoke-Step 'comment-check' $Root @('pwsh', '-NoProfile', '-File', $check, '-Root', $Root)
        Invoke-Step 'comment-purity' $Root @('pwsh', '-NoProfile', '-File', $purity, '-Root', $Root)
    }
}

$failed = @($codes | Where-Object { $_ -ne 0 })
if ($failed.Count -gt 0) { exit 1 }
exit 0
