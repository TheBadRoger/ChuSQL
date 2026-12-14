# 项目门禁

本页面向开发者，说明如何运行门禁和定位失败步骤。先安装 Git、PowerShell 7、Cargo、Clippy、Stack 和项目指定的 GHC，在 Git 工作区根目录运行以下命令。

## 选择检查范围

```powershell
pwsh -NoProfile -File gate-check/run-gate.ps1                 # 全量验收
pwsh -NoProfile -File gate-check/run-gate.ps1 -Only stack     # Haskell
pwsh -NoProfile -File gate-check/run-gate.ps1 -Only cargo     # Rust
pwsh -NoProfile -File gate-check/run-gate.ps1 -Only comments  # 注释
```

全量门禁先构建存储动态库，再并行执行三条车道。只运行 Rust 或注释检查时，会跳过动态库构建。

| 车道 | 检查内容 |
| --- | --- |
| cargo | 运行 `cargo test --release` 和 `cargo clippy --all-targets -- -D warnings`。局部检查可用 `-NoLint` 跳过 Clippy |
| stack | 从 `chusql-cli` 启动一次 Stack，串行构建并重跑 engine、server、cli 和 bootstrap 的测试。某个包失败后继续检查可运行的包 |
| comments | 检查 Git 跟踪和未忽略的新源码的注释规范。另对工作区相对索引有变化的文件报告去掉整行注释后的差异 |

Haskell 测试加载 `chusql-core/storage/target/release` 下的动态库。`cargo build --release` 失败时，门禁立即退出。同一工作区请串行运行 Stack。需要重建时，`-Clean` 清理 CLI 所在 Stack 项目的本地包工件，`-Full` 还清理依赖副本。两个选项仅在运行 stack 车道时生效。

## 定位失败

1. 查看末尾的 `GATE_EXIT`。值为 0 表示通过，值为 1 表示失败。`STEPS` 列出构建和所选车道的退出码。
2. 根据 `STEP_EXIT <步骤> <退出码>` 找到失败步骤。Haskell 四套测试共用 `stack-test`，按输出中的包名定位失败用例。
3. 在 `logs/<车道>.log` 和 `logs/<车道>.err.log` 查看标准输出和错误输出。动态库构建的日志名为 `build`。注释规范问题会使检查失败，注释纯度差异仅供审阅。

局部改动运行受影响模块的检查，较大改动运行全量门禁。在 Git 提交正文记录验证范围、结果和未执行的用例。用 `git log -n 10 --format=full` 查看近期记录。
