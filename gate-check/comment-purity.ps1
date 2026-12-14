param([string]$Root = (Split-Path -Parent $PSScriptRoot))
$ErrorActionPreference = 'Stop'

# 去掉整行注释后对比工作区和 Git 索引，仅报告差异。
Set-Location $Root
$files = @(& "$PSScriptRoot/source-files.ps1" -Root $Root -Changed)

# 判断本行是否只有注释
function Is-CommentLine([string]$l, [string]$ext) {
    switch ($ext) {
        '.hs' { return $l -match '^\s*--' }
        '.rs' { return $l -match '^\s*//' }
        '.js' { return $l -match '^\s*(//|/\*|\*)' }
        '.css' { return $l -match '^\s*(/\*|\*|//)' }
        '.html' { return $l -match '^\s*(<!--|-->)' }
        default { return $l -match '^\s*#' }
    }
}
# 去掉整行注释和行末空白
function Strip-Comments([string[]]$lines, [string]$ext) {
    $out = New-Object System.Collections.Generic.List[string]
    foreach ($l in $lines) { if (-not (Is-CommentLine $l $ext)) { $out.Add($l.TrimEnd()) } }
    return , $out
}

$pure = 0; $new = 0; $diffFiles = @()
foreach ($f in $files) {
    $rel = [IO.Path]::GetRelativePath((Get-Location).Path, $f.FullName).Replace('\', '/')
    $original = @(git show ":$rel" 2>$null)
    if ($LASTEXITCODE -ne 0) { $new++; continue }
    $wt = Strip-Comments @(Get-Content -LiteralPath $f.FullName) $f.Extension.ToLower()
    $idx = Strip-Comments $original $f.Extension.ToLower()
    if ($wt.Count -eq $idx.Count) {
        $same = $true
        for ($i = 0; $i -lt $wt.Count; $i++) { if ($wt[$i] -cne $idx[$i]) { $same = $false; break } }
        if ($same) { $pure++; continue }
    }
    $diffFiles += $rel
}

"工作区改动文件: $($files.Count)"
"仅注释变更（去注释后与 index 完全相同）: $pure"
"index 无基线（新文件，跳过）: $new"
"含非注释差异的文件: $($diffFiles.Count)"
$diffFiles
