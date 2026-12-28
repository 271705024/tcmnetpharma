# TCMNP / tcmnetpharma — 测试与 CI 流程（QA 清单）

> 范围决策（2026-10-30 boss 拍板）：**只做「科学分发 + 开源 + 论文复现」，不投 CRAN**；
> CI **默认建在 Gitee**（实际可运行门禁经 Gitee→GitHub 镜像在 GitHub Actions 上跑）。
> 本文件为可勾选的收尾测试清单与流程设计，随进度更新状态。
> CI 文件位于本包仓库根：`.github/workflows/ci.yml` 与 `.gitee/workflows/ci.yml`。

---

## 1. 目标与范围

| 项 | 内容 |
|---|---|
| 交付形态 | 一站式 exe + 数据自动下载（非技术用户）；开源 R 包；配套论文 |
| 测试目标 | 复现性证据（CI 绿 = 包可在干净 Linux 跑通）、回归门禁、发布前验收 |
| **不做** | CRAN 准入（`--as-cran` 严格整改、全平台 devel 矩阵暂不做） |
| 当前状态 | 本机 `R CMD check` 修复后无 ERROR（WARNING/NOTE 为直接目录跑 check 的假阳性，已清）；covr **84.2%**；R 包 33 测试文件/320+ test_that 块全绿；GUI 19 用例；Python 9 单测；数据契约 E2E 通过 |

---

## 2. 测试分层映射（标准流程 → 本项目）

| 标准层级 | 本项目对应物 | 状态 |
|---|---|---|
| 静态分析 | R CMD check（已含）；lintr / goodpractice 门禁 | ⚠️ 缺 lintr（P2，未做） |
| 单元测试 | R 包 34 测试文件/320+ test_that 块 + Python 9 单测 + GUI 19 用例 | ✅ 已具备（covr 实测全绿） |
| 集成测试 | GUI IPC 契约 (`gui-app/tests/test-ipc-contract.py`)、数据契约 (`tests/testthat/test-data-contract.R`) | ✅ 已具备 |
| 系统/端到端 | R 侧 `tests/testthat/test-smoke-all-exports.R`；**exe 分发链路** | ⚠️ 自动部分已脚本化（`tools/verify-exe-clean-env.ps1`），**等干净机执行**（P0-2） |
| 验收测试 | 非技术用户干净环境一键跑通 | ⚠️ 剩 2 项人工确认（P0-2，手动门禁） |
| 兼容/多平台 | 仅本机 Windows；`R CMD check` 多平台 | ✅ CI Linux `release` 绿；`oldrel-1` 观察道（非阻断，已随本轮推送）；多 OS 仍不做 |
| 性能/负载 | 代表数据量级内存/耗时 | ✅ 已实测（§7.4），此前表格误记为「未做」，2026-11-11 校正 |
| 回归 | 全量套件 + CI 每次跑 | ✅ CI 每次 push 全量跑（run #8 起转绿） |
| 发布/可复现 | SHA-256 清单 + 签名 tag + Zenodo 双 DOI | ✅ `tools/verify-manifest.py` 已落地，两份真实 manifest 实测可还原（§8） |

---

## 3. CI 门禁设计（双文件，位于包仓库根）

仓库 push Gitee（`git@gitee.com:ZJX261/tcmnetpharma.git`）→ 自动镜像 GitHub。CI 采用两份一致文件：

- **`.github/workflows/ci.yml`（真正执行）**：`r-lib/actions` 在 `ubuntu-latest` 装 R（`release`）、apt 装系统库、`BiocManager`+`remotes` 装 CRAN+Bioconductor+Remotes 依赖、`rcmdcheck` 跑 `R CMD check`（`--no-manual`，`error_on=error`）+ 非阻断 covr 覆盖率。包在仓库根（`.`）。
- **`.gitee/workflows/ci.yml`（Gitee 侧主声明）**：纯 shell `run:`，在 Linux runner 上自行 apt 装 R 与依赖后跑同一套 check。**Gitee Go 不解析 `uses: actions/*`，故全部自包含**。需 boss 在 Gitee 网页开启 Gitee Go + 绑定 Linux runner。

**CI 顺带消除的本地地雷**：`rcmdcheck` 在临时库构建并检查包，`test_check("tcmnetpharma")` 跑的是刚构建的新包，而非本机可能残留的旧 `TCMNP`（见 `tests/testthat.R` 注释的脆弱依赖）。

---

## 4. 收尾测试清单（P0 / P1 / P2）

### P0 — 发布前必须过

- [x] **P0-1 CI 门禁**：`.github/` + `.gitee/` 双 YAML 已建；GitHub 侧自动跑 `R CMD check` + testthat。
  - 待 boss：① push 到 Gitee 验证镜像触发；② 在 Gitee 网页启用 Gitee Go（如需 Gitee 侧也跑）。
- [ ] **P0-2 干净环境 exe 端到端验收**（核心交付目标，**仍未签收**）：
  - ✅ 自动部分已落地：`tools/verify-exe-clean-env.ps1`（S1 洁净环境 / S2 分片 SHA-256 / S3 包结构+19 parquet+声明 / S4 包内 R 无头功能冒烟 / S5 GUI 进程存活 / S6 验收报告）。中文操作说明见 [`QA-EXE-ACCEPTANCE.md`](QA-EXE-ACCEPTANCE.md)。
  - ⚠️ **口径修正（2026-11-11 实测 v0.2.1 final zip）**：exe 是**自包含**发行包，19 个 parquet 已在 `packages/library/tcmnetpharma/extdata/`，包内**没有** `fetch-data.R`、也**没有**首启 Zenodo 下载。原第 4 步「触发首次运行自动拉取数据」属于 R 包 / CI 构建层（决策 1b），误套到 exe 层，已删除。
  - 新验收步骤：① 洁净 Windows 机（无系统 R / 无本包 / 无残留环境变量）；② 合并分片并按 `SHA256SUMS.txt` 校验；③ 完整解压；④ 跑 `verify-exe-clean-env.ps1 -BundleRoot ... -ReleaseDir ... -LaunchGui`；⑤ **人工**确认 GUI 窗口、四步分析、PNG/CSV 导出并把结果贴进自动生成的 `acceptance-report-<时间戳>.md`。
  - **仍需 boss 手动**：AI 无第二台机、无 exe 运行环境，⑤ 不可代跑。脚本自检记录见 `QA-EXE-ACCEPTANCE.md` §7。
  - ⚠️ **已发布制品**（v0.2.1 final zip / 7 分片）内声明文本仍是旧口径，脚本会照实报 S3b **WARN**（不影响运行）。**2026-11-11 已修全部源模板与仓库引用文件**（概念 DOI、0.2.1、双作者署名，详见 `QA-EXE-ACCEPTANCE.md` §6），并给脚本补了署名 / 旧版本串 2 条判据。重发制品需重建 + 重切分片 + 重传（对外动作、需凭证），**回退 boss 手动决定**；重发前报告注「已知：源已修、制品待重发」即可，不阻断功能验收。

### P1 — 复现性增强（建议发版前）

- [x] **P1 覆盖率 covr**：`Suggests: covr` + `tools/coverage.sh` 已就位；**本机实测 84.2%**（最大盲区 `tcm_kegg.R` 8.5%，绘图类 50–70%，其余 85–100%）。交互报告见 `coverage-report/index.html`（**作者本地审计产物，未随仓库分发**；可用 `tools/coverage.sh` 复现）。KEGG 函数因不随包分发（运行时联网抓取）覆盖率低属预期。
- [x] **P1 多版本 R（已推送 Gitee `main`）**：`.github/workflows/ci.yml` 加 `matrix.r = [release, oldrel-1]`，`fail-fast: false`，`oldrel-1` 设 `continue-on-error`（**非阻断观察道**，避免老版本 Bioc/Remotes 依赖把已绿门禁染红）；`covr` 只在 `release` 跑，artifact 名带 R 版本。`.gitee/workflows/ci.yml` 保持单版本并注明差异。**检查项名变为 `check (release)` / `check (oldrel-1)`**（若配了分支保护需同步改名）；升为阻断门禁需另一次 go-decision。
- [x] **P1 数据完整性 E2E（本机部分）**：`tools/fetch-data.R` 已从 Zenodo 拉 19 个 parquet（184M）落 `inst/extdata` 并被 `.gitignore` 正确忽略；`test-data-contract.R` 隔离跑**全绿**（schema/维度/类型/关键链契约对真实数据成立）。2026-12-28 起 `tools/fetch-data.R` 已按 `tools/data-sha256sums.txt` 逐文件校验大小与 SHA-256、支持完整跳过与断点续传（bug 1228 / BUG-06）；发布版本断言仍建议作为手动/定时任务。
- [x] **P1 可复现/归档校验**：新增 `tools/verify-manifest.py`（复用 `make-manifest.py` 的 `sha256_of()`，校验行格式 / 条数与 `# files:` 一致 / 路径不越界 / 文件存在 / SHA-256 逐条相符）。实测：两份真实 manifest（数据集 19 文件、软件快照 1 文件）**均可还原**；自检 4 条异常路径（篡改、缺失、坏行、条数不符）全部被检出。见 §8。

### P2 — 卫生与加固（可延后）

- [ ] **P2 lintr / goodpractice** 静态门禁。
- [x] **P2 性能基准**：代表链路实测（R 4.6.1，真实 184M 数据）：`disease_target` 0.29s/2505行、`tcm_intersect_target` 2.05s/1115交集、`tcm_ppi` 0.10s/1446边、`ppi_plot+ggsave` 1.97s、**`tcm_enrich` 三源离线 53.9s**（首次加载 clusterProfiler/DOSE 固定开销）、**峰值内存 ~776 MB**。16GB 非技术机可承受。
- [x] **P2 secret 扫描 + 下载校验**（2026-12-28 收口）：
  - ✅ **凭证扫描已完成**（2026-11-11，作者本地审计，未随仓库分发）：`tools/qa-audit.py secrets`，复用 `tools/git-hooks/pre-commit` C5 规则，扫两仓库 656 个已跟踪文本文件 → **0 内容命中 / 0 可疑路径**。报告 `docs/secret-scan-2026-11-11.md`（母工作区私有）。
  - ✅ **下载 SHA-256 校验已做**（2026-12-28，bug 1228 / BUG-06）：`tools/fetch-data.R` + `tools/data-sha256sums.txt` 锁定 Zenodo v1.3.0 的 19 个 parquet，逐文件校验大小/哈希，支持跳过与断点续传；官方源严格校验，自定义镜像仅作提示。
  - ⬜ lintr / goodpractice 仍未做。

---

## 5. 铁律相关审计结论（发版前复查项）

- **铁律 91「随机夹具定时炸弹」**：✅ 已规避。所有 `runif/sample` 前均跟 `set.seed(...)`（helper-enrich-fixture、tests/testthat/test-smoke-all-exports.R、test-sankey-*.R、test-pathway-ccplot-render 等），确定性夹具，不会 flake。
- **铁律 90「遗留脚本失效」**：✅ **静态审计已完成**（2026-11-11）：`tools/qa-audit.py legacy` 扫 `data-raw/`、`tools/`、`TCMNP-main/tools/` 共 **144 个脚本**（.py/.sh/.R/.ps1）→ 语法失败 **0**、CRLF/BOM **0**、自称废弃 **0**、需复核 **4**（均为 `library(TCMNP)` / `TCMNP::` 字样，逐一核对为历史注释或 git-hook 测试夹具，无活代码失效）。报告 `docs/legacy-script-audit-2026-11-11.md`（**作者本地审计，未随仓库分发**）。
  - 限制：只读静态扫描，**未实跑**有写副作用的上传/下载/导出脚本；`tools/fetch-data.R` 此前已实测可跑（拉 19 个 parquet 成功）。
  - 注：`TCMNP` 仍是数据集名 / 仓库名，裸字面量不算失效；真正的旧包 API 调用才有风险。
- **`tests/testthat.R` 旧包依赖**：⚠️ 本地依赖"旧包 TCMNP 已卸载"才能测对新包；**CI 已绕开**（临时库构建）；但本地跑测试仍须遵守其新鲜度守卫。

---

## 6. go-decision 记录

| 决策点 | 结论 | 时间 |
|---|---|---|
| 是否投 CRAN | 否（只科学分发+开源+论文复现） | 2026-10-30 |
| CI 建在哪 | 默认 Gitee；实际可跑门禁经镜像在 GitHub Actions | 2026-10-30 |
| 多平台 check | 暂不做全平台 devel 矩阵；CI 先上 Linux release | 2026-10-30 |
| 覆盖率门槛 | 不强制；先出报告看盲区 | 2026-10-30 |
| A 线（收尾测试闭环）先行 | boss「开工」→ 按 2026-11-11 推荐路线 A 执行，市场上架（B 线）留后 | 2026-11-11 |
| P0-2 验收形态 | 改为「exe 自包含 + 半自动脚本 + 2 项人工确认」；删除「首启拉取数据」误述 | 2026-11-11 |
| CI oldrel-1 | 只作**非阻断观察道**，不升为阻断门禁；已随本轮推送 | 2026-11-11 |
| 已发布 exe 文档口径 | 只登记 WARN，**不擅自改已发布制品**（对外动作） | 2026-11-11 |

**下一步（待 boss）**：① **在干净 Windows 机执行 P0-2**（唯一卡发布的硬项），把 `acceptance-report-*.md` 贴回本清单；② 拍板是否修 `CITATION.txt` / `使用说明.txt` 口径并重建/替换发行包文本；③ 决定是否把本轮本地改动 commit + push Gitee（会触发 CI，检查项名变化）；④ 决定是否补下载 SHA-256 校验、lintr 门禁；⑤ B 线市场上架（S1 起步）另起一轮。

---

## 7. 本机实测结果（2026-10-30 收尾，不依赖第二台机）

### 7.1 R CMD check 修复链路（CI 两次失败根因 + 修复）
| 提交 | 现象 | 根因 | 修复 |
|---|---|---|---|
| `7f81f7c` | Step5 依赖安装失败、run 仅 1m12s | GitHub Actions 共享 IP 拉 `ggsankey` 的 `Remotes` 触发 60次/时 API 限流 | 注入 `GITHUB_PAT: ${{ secrets.GITHUB_TOKEN }}`（额度 60→5000/时） |
| `c154dea` | `Required fields missing: Author/Maintainer` 致命 ERROR | R 4.6.1 check 元数据校验无法从 `Authors@R` 单独派生 author/maintainer（磁盘值有效、`read.dcf`+`eval` 可解析出含 `cre` 的 person） | 补显式 `Author:`/`Maintainer:` 字段 |
| `8fd154d` | `.github`/`.gitee` 误打进 tarball → hidden-files NOTE | `.Rbuildignore` 漏这两项 | 加 `^\.github$`/`^\.gitee$` |
| `b485299` | NEWS 未发布小节缺版本号 → WARNING；`.gitattributes` hidden NOTE | NEWS 解析需版本 token；`.gitattributes` 未排除 | 未发布小节补 `tcmnetpharma 0.2.1` 前缀；`.Rbuildignore` 加 `^\.gitattributes$` |

> 注：`rcmdcheck` 在 CI 先 `R CMD build`（应用 `.Rbuildignore`）再 check，故「LICENSE 未提及」「meta-information: should be prepared by build」「`..Rcheck`」等项均不会在 CI 出现——本机此前是直接对源码目录跑 check 产生的假阳性。

**现状**：本机修复后 `R CMD check` EXIT=0、无 ERROR；上述 WARNING/NOTE 在 CI 下将不再命中。`installed size 191.7 Mb`（含 183Mb 数据）为 INFO，非阻塞。

### 7.2 覆盖率（covr 3.6.5，本机 R 4.6.1）
- **总行覆盖率 84.2%**；320+ test_that 块全绿（covr 构建 + 跑测无失败）。
- 最大盲区 `R/tcm_kegg.R` **8.5%**（KEGG 不随包分发、运行时联网抓取，低覆盖属预期）。
- 绘图类 50–70%（dock_plot / etcm / venn_plot / enrich-order / enrich-source / alluvial_dot / tcm_sankey_dot / degree_plot / dot_sankey* / pathway_cirplot）；其余多在 85–100%。
- 交互报告：`coverage-report/index.html`（**作者本地审计产物，未随仓库分发**；由 `tools/coverage.sh` 或 `covr::report()` 复现；可直接点开看每行未覆盖代码）。

### 7.3 数据完整性 E2E（本机部分）
- `tools/fetch-data.R` 从 Zenodo（TCMNP_1.3.0）拉 **19 个 parquet（184M）** 落 `inst/extdata`，被 `.gitignore` 正确忽略（不入库、随发布另分发）。
- `tests/testthat/test-data-contract.R` 隔离跑**全绿**：核心数据集 schema、compat/standard 列集、Layer A 两列语义、疾病本体映射表均对真实数据成立（关键链 `PTGS2` 可查、`Herb_cn_name` 去重 > 1000 成立）。

### 7.4 性能基准（R 4.6.1，真实 184M 数据，已安装包）
| 步骤 | 耗时 | 规模 |
|---|---|---|
| `disease_target('Asthma')` | 0.29s | 2,505 行 |
| `tcm_intersect_target('麻黄','Asthma')` | 2.05s | 1,115 交集靶点 |
| `tcm_ppi(min_score = 900)` | 0.10s | 1,446 边 |
| `ppi_plot` + `ggsave` | 1.97s | 50 节点裁剪出图 |
| `tcm_enrich(GO+Reactome+WikiPathways)` | **53.9s** | 三源离线富集（首次加载 clusterProfiler/DOSE 固定开销，预期） |
| 峰值内存 | ~776 MB | 16GB 非技术机可承受 |

---

## 8. 2026-11-11 收尾闭环实测（承接共享会话「软件项目收尾的测试流程与需求」）

### 8.1 结果总览

| 项 | 结果 | 证据 |
|---|---|---|
| P0-2 半自动验收脚本 | ✅ 已落地 | `tools/verify-exe-clean-env.ps1` + `docs/QA-EXE-ACCEPTANCE.md` |
| P0-2 实际干净机验收 | ⬜ **仍未做** | 需 boss 第二台机 |
| P1 归档可还原 | ✅ 工具 + 真实验证 | `tools/verify-manifest.py`；2 份真实 manifest 全绿，4 条异常路径全检出 |
| P1 CI 多版本 R | ✅ 已落地并推送 | `.github/workflows/ci.yml` matrix；YAML 解析通过、LF/无 BOM/无 tab |
| P2 凭证扫描 | ✅ 0 命中 | `docs/secret-scan-2026-11-11.md`（656 文件，作者本地，未随仓库分发） |
| 铁律 90 遗留脚本 | ✅ 静态审计完成 | `docs/legacy-script-audit-2026-11-11.md`（144 脚本，0 语法失败，作者本地，未随仓库分发） |
| P2 lintr / 下载签名校验 | ✅ 下载校验已做 / ⬜ lintr 未做 | `tools/data-sha256sums.txt`（19 文件 SHA-256 + 大小，bug 1228 / BUG-06） |

### 8.2 本轮新增 / 修改文件

| 文件 | 动作 | 说明 |
|---|---|---|
| `TCMNP-main/tools/verify-exe-clean-env.ps1` | 新增 | 6 步干净机验收，全 ASCII 字面量（防 PS 5.1 编码坑） |
| `TCMNP-main/docs/QA-EXE-ACCEPTANCE.md` | 新增 | 中文操作说明 + 已知口径漂移 + 自检记录 |
| `TCMNP-main/tools/verify-manifest.py` | 新增 | 归档可还原校验，复用 `make-manifest.py` 的哈希实现 |
| `TCMNP-main/.github/workflows/ci.yml` | 修改 | 加 `release`/`oldrel-1` matrix，老版本非阻断 |
| `TCMNP-main/.gitee/workflows/ci.yml` | 修改 | 仅注释说明两文件差异，运行逻辑不变 |
| `TCMNP-main/docs/QA-CHECKLIST.md` | 修改 | §2/§4/§5/§6/§8 状态回填与口径修正 |
| `tools/qa-audit.py`（母工作区私有，未随仓库分发） | 新增 | 遗留脚本 + 凭证只读审计器 |
| `docs/legacy-script-audit-2026-11-11.md`、`docs/secret-scan-2026-11-11.md`（母工作区私有，未随仓库分发） | 新增 | 审计报告 |
| `docs/PROGRESS.md`（母工作区） | 修改 | 追加本轮进展 |
| `TCMNP-main/CITATION.cff`、`inst/CITATION`、`README.md` | 修改 | 口径修复：双作者署名（Zheng, JianXiao + Yu, Hui Juan）、软件概念 DOI、0.2.1 |
| `data-raw/exe-bundle/{CITATION,使用说明,数据来源与许可}.txt`（母工作区） | 修改 | 发行包文本模板口径修复（含新发现的第 5 处） |
| `data-raw/zenodo-dataset/README.md`、`gui-app/DESCRIPTION`（母工作区） | 修改 | 数据集 README 引用段署名；GUI 版本 0.2.0→0.2.1 |

> **2026-11-11 boss 指令「修修修，推推推」：本轮改动已 commit 并 push 到 Gitee `main`；GitHub 侧由 Gitee 镜像同步。** 推送会触发 CI，检查项名改为 `check (release)` / `check (oldrel-1)`（若配了分支保护需同步改名）。母工作区 `D:/update new R` 按设计**无 remote**（含论文初稿/私有笔记，仅本地版本控制），其改动只做本地 commit。

### 8.3 主动复核发现的三处失实 / 缺陷（已登记）

| # | 问题 | 处理 |
|---|---|---|
| 1 | QA 清单 P0-2 原第 4 步「首启自动拉取数据 / `fetch-data.R`」不适用于 exe：实测 v0.2.1 final zip 已内置 19 parquet、无该脚本 | 删去该步，改写为「内置数据完整性 + 包内 R 无头冒烟」 |
| 2 | 发行包 `CITATION.txt` / `使用说明.txt` 仍是 0.2.0 口径：数据用版本 DOI `23681367`、软件条目无 DOI、缺导师署名 | 2026-11-11 已修源模板（并查出第 5 处 `数据来源与许可.txt`）+ 包仓库 `CITATION.cff`/`inst/CITATION`/`README.md` + 数据集 README；验收脚本补 2 条判据。**已发布制品未替换**（会改变全部分片哈希，属对外动作）→ 待 boss 决定是否重发 |
| 3 | §2 分层表把「性能基准」记为「未做」，但 §4 P2 早已勾选并实测 | 表格同步为 ✅ |

### 8.4 自检凭证

- PowerShell 5.1 `[Parser]::ParseFile` → `PARSE_OK`（2,729 tokens，0 error）；mock 全流程 S1–S6 分支均按预期产出；真实 R 失败路径不崩脚本。
- 验收判据逐条对 v0.2.1 final zip（12,787 条目）核验后写入，未凭注释推断。
- `verify-manifest.py`：baseline 0 / 篡改 1 / 缺失 1 / 坏行 1 → `SELFTEST: PASS`。
- `qa-audit.py`：排除自身避免规则字面量自命中；收紧「废弃标记」正则，避免错误提示文案误判。
- CI YAML：PyYAML 解析通过，`matrix`、`r-version`、artifact 名、coverage 条件均符合预期；LF / 无 BOM / 无 tab。
- 口径修复自检（2026-11-11）：`CITATION.cff` PyYAML 解析通过（双作者、双概念 DOI、0.2.1）；`inst/CITATION` 经 `utils::readCitationFile(..., meta=list(Encoding="UTF-8"))` 解析出 2 条 bibentry，作者均为 `JianXiao Zheng` + `Hui Juan Yu`；11 个改动文件全部 UTF-8 / LF / 无 BOM / 无 tab。
- 验收脚本增补判据后语法 `PS_PARSE_OK`（2,861 tokens）；**新旧模板对照**：装新模板的 mock → S3 全 PASS、**零 WARN**；换回真实 v0.2.1 zip 内旧声明 → **7 条 WARN**（缺两个概念 DOI / 版本漂移 / 缺署名 / 3 份 txt 含 `0.2.0`），中文名文件正确识别无乱码。
