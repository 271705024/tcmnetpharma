# 干净机 exe 端到端验收（P0-2）操作说明

- **日期**：2026-11-11
- **适用**：`tcmnetpharma-0.2.1-windows-final.zip`（及同结构后续发行版）
- **配套脚本**：`tools/verify-exe-clean-env.ps1`
- **上层清单**：[`QA-CHECKLIST.md`](QA-CHECKLIST.md) §4 P0-2
- **谁来跑**：boss 在**一台全新/洁净的 Windows 机**上执行；AI 无第二台机、无 exe 运行环境，不能代跑。

---

## 一、为什么需要这份说明（口径修正）

原 `QA-CHECKLIST.md` P0-2 第 4 步写的是「触发首次运行自动拉取数据 → 确认 `tools/fetch-data.R` 从 Zenodo 拉取成功、落盘、sha256 校验通过」。

**2026-11-11 实测核对 `tcmnetpharma-0.2.1-windows-final.zip` 后确认：这一步不适用于 exe 分发层。**

| 核对项 | 实际结果 |
|---|---|
| 包内数据 | **19 个 parquet 已内置**于 `packages/library/tcmnetpharma/extdata/` |
| `tools/fetch-data.R` | 包内**不存在** |
| 启动入口 | 根目录 `tcmnetpharma.exe`（3,208,720 B），另有 `bin/rdesk-launcher.exe` |
| 首次启动 | 《使用说明》写的是「软件在加载数据」，不是联网下载 |
| 分发层口径 | **exe = 数据内置 + 自包含 R runtime**；「数据外置 + 运行时按需拉取」只适用于 **R 包 / CI 构建层**（决策 1b） |

因此验收改为：**校验内置数据完整 + 用包内 R runtime 做无头功能冒烟**，而不是等一个永远不会发生的下载。QA 清单已同步修正。

---

## 二、前置准备（boss 手动）

1. 准备一台干净 Windows（无系统 R、无 `tcmnetpharma` 安装残留、无 `R_LIBS*` / `TCMNETPHARMA_*` 环境变量）。
2. 从 GitHub Release `v0.2.1` 下载 9 个分片、`merge-parts.bat`、`SHA256SUMS.txt` 到同一目录（例：`D:\release`）。
3. 按 Release 页说明合并分片，得到 `tcmnetpharma-0.2.1-windows-final.zip`，**完整解压**（不要在压缩包里双击）。
4. 把 `tools/verify-exe-clean-env.ps1` 拷到该机器任意位置（脚本自包含，不依赖仓库其它文件、不联网、不需管理员权限）。

---

## 三、一条命令跑完自动部分

在 PowerShell（5.1 即可）中：

```powershell
powershell -ExecutionPolicy Bypass -File .\verify-exe-clean-env.ps1 `
  -BundleRoot  "D:\release\tcmnetpharma-0.2.1-windows" `
  -ReleaseDir  "D:\release" `
  -LaunchGui
```

| 参数 | 说明 |
|---|---|
| `-BundleRoot` | 解压后的目录（含 `tcmnetpharma.exe`）。省略时尝试自动探测 `tcmnetpharma-*-windows` |
| `-ReleaseDir` | 含 `SHA256SUMS.txt` 的下载目录；给了才校验分片哈希 |
| `-LaunchGui` | 额外启动 exe 并检查 20 秒后进程仍存活 |
| `-SkipCleanEnvCheck` | 把 S1 的环境不洁净从 FAIL 降为 WARN。**正式验收不要用**，只用于开发机复跑 |
| `-ReportDir` | 验收报告输出目录，默认当前目录 |

**退出码**：`0` = 无自动失败（仍需人工确认）；`1` = 有 FAIL，不得签收 P0-2；`2` = 脚本自身错误（如路径不存在）。

脚本会在 `-ReportDir` 生成 `acceptance-report-<时间戳>.md`，含每一步 PASS/FAIL/WARN/SKIP、机器信息与**人工确认清单**，直接附进发布审查记录即可。

---

## 四、六个自动检查步

| 步 | 检查内容 | 判据来源 |
|---|---|---|
| S1 | 干净环境：PATH 上无 `R.exe`/`Rscript.exe`、无 `R_LIBS*`/`R_USER`/`R_HOME`/`R_ENVIRON`/`TCMNETPHARMA_*` 残留、用户 R 库无旧 `tcmnetpharma` | P0-2 前提 |
| S2 | 下载完整性：`SHA256SUMS.txt` 每一行 `<64hex>  <file>` 逐个重算 SHA-256 | Release 现有清单 |
| S3 | 包结构：14 个必需文件（含 `runtime/R/share/Rd/macros/system.Rd` 这个历史致命项）、19 个 parquet 非空、4 份声明/页面内容特征 | 复用 `data-raw/tools/build_app.py` `[4/5] verify` 的 `REQUIRED` / `DOC_SPECS`，不另立判据 |
| S3b | 元数据口径：CITATION 是否含两个**概念 DOI**、版本号是否与 `BUILD-INFO.txt` 一致 | **WARN**，见第六节已知问题 |
| S4 | 无头功能冒烟：用**包内** `runtime/R/bin/x64/Rscript.exe` 跑 `library(tcmnetpharma)` → `extdata` 可读 → `disease_target("Asthma")` 返回 >100 行 | 本机性能基准（2,505 行 / 0.29s） |
| S5 | GUI 启动：`tcmnetpharma.exe` 存活 20 秒 | 进程级，UI 仍需人眼 |
| S6 | 生成中文说明配套的英文验收报告 | 可追溯留痕 |

> S4 只调用包内 R runtime，绝不碰系统 R；这也是「干净机」验收能证明自包含性的关键一步。

---

## 五、人工确认清单（脚本不做，boss 必做）

- [ ] GUI 窗口正常打开，不是空白页/占位页（历史事故：443.6 MB 空壳包）。
- [ ] 第一步 数据查询：输入中药（如「麻黄」）或基因，返回非空表格。
- [ ] 第二步 交集靶点：结果非空。
- [ ] 第三步 功能富集：GO / Reactome / WikiPathways 离线跑通。
- [ ] 第四步 网络拓扑：图能渲染。
- [ ] 导出 PNG 与 CSV，并各自打开确认内容正确。
- [ ] 把异常文本/截图附到 `acceptance-report-*.md`。

---

## 六、发行包文档口径漂移（2026-11-11 发现，源模板已修）

2026-11-11 实测 v0.2.1 制品时发现口径漂移；**当日已把源模板与仓库引用文件全部对齐权威口径**（2026-11-05 拍板）：软件概念 DOI `10.5281/zenodo.23688902`、数据概念 DOI `10.5281/zenodo.23681366`、版本 `0.2.1`、署名 `Zheng, JianXiao` + `Yu, Hui Juan`（第二、通讯）。

| 位置 | 修复前 | 修复后 |
|---|---|---|
| `CITATION.txt` 数据条目 | 版本 DOI `23681367`（旧制品内） | 概念 DOI `23681366` |
| `CITATION.txt` 软件条目 | 仅 GitHub URL、无 DOI、`Version 0.2.0` | 补软件概念 DOI `23688902`、`Version 0.2.1` |
| `CITATION.txt` 署名 | 仅 `Zheng, J.` | 双作者（含通讯标注） |
| `使用说明.txt` 头部 | 版本 0.2.0 | 版本 0.2.1 |
| `数据来源与许可.txt` 引用段（本轮**新发现**的第 5 处） | `Zheng, J.` + 0.2.0、无软件 DOI | 双作者 + 0.2.1 + 双概念 DOI |

**已同步修正**：父工作区 `data-raw/exe-bundle/{CITATION,使用说明,数据来源与许可}.txt`、`data-raw/zenodo-dataset/README.md`、`gui-app/DESCRIPTION`（0.2.1）；包仓库 `CITATION.cff`、`inst/CITATION`、`README.md`。构建时由 `data-raw/tools/build_app.py::_inject_bundle_docs()` 幂等复制，**下一次 repack 自动带上**。

**验收脚本已补 2 条 WARN 判据**：`CITATION.txt` 缺 `Yu, Hui Juan`、根目录任一 `*.txt` 含旧版本串 `0.2.0`（覆盖两份中文名声明；判据全 ASCII，避开 PS 5.1 读 UTF-8 无 BOM 脚本的中文乱码坑）。**新构建包应 S3b 零 WARN**。

> ⚠️ **已发布 Release 资产未替换**：`tcmnetpharma-0.2.1-windows-final.zip` 与 9 个分片内仍是修复前文本，脚本对它会照实报 WARN。
> 替换会改变 zip 及全部分片的 SHA-256，须重建 → 重切分片 → 重算 `SHA256SUMS.txt` → 重传（对外动作、需凭证，按项目规矩回退 boss 手动）。
> 在重发之前，P0-2 报告里的 S3b WARN 请标注「已知：源已修、制品待重发」，**不阻断功能验收**。

---

## 七、脚本自检记录（2026-11-11）

| 检查 | 结果 |
|---|---|
| PowerShell 5.1 语法 | `[Parser]::ParseFile` → `PARSE_OK`，2,729 tokens，0 error |
| 判据对真实制品是否成立 | 直接读 v0.2.1 final zip（12,787 条目）核对 11 个必需路径全部存在、19 parquet 齐全、4 份声明特征串命中 |
| mock 全流程 | `D:\R\tmp\tcmnp_qa_selftest_v6u2f6bo`：S1 WARN / S2 PASS（2 个分片哈希）/ S3 PASS×3 + WARN×3 / S4 FAIL（mock 无真实 R 包）/ S5 SKIP / S6 报告生成；退出码 1 符合预期 |
| 真实 R 失败路径 | 把系统 `Rscript.exe` 放进 mock 后重跑，S4 报 `rc=-1073741515`（缺 R DLL），脚本未崩、报告仍生成 → 验证 `2>&1` + `ErrorActionPreference` 处理有效 |
| 已修脚本缺陷 | PS 5.1 `Get-ChildItem Env:` 遇大小写重复环境变量键会抛「已添加了具有相同键的项」→ 改用 `System.Environment.GetEnvironmentVariables().Keys` |

> **未做**：真实干净机上的完整验收。这一步只能由 boss 在第二台机执行，AI 不能代替。
