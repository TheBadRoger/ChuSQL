param([Parameter(Mandatory)][string]$Root, [switch]$Changed)

# 两项注释检查共用源码范围。纯度检查只需比较工作区相对索引有变化的文件。
$dirs = @('chusql-core', 'chusql-server', 'chusql-cli', 'chusql-bootstrap', 'benchmark', 'scripts', 'gate-check')
$mode = if ($Changed) { '--modified' } else { '--cached' }
$paths = git -C $Root -c core.quotepath=false ls-files $mode --others --exclude-standard -- @dirs
if ($LASTEXITCODE -ne 0) { throw '无法从 Git 获取门禁源码列表' }
foreach ($path in $paths) {
    if ($path -notmatch '\.(hs|rs|js|css|html|ps1|sh)$') { continue }
    $file = Join-Path $Root $path
    if (Test-Path -LiteralPath $file -PathType Leaf) { Get-Item -LiteralPath $file }
}
