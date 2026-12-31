# QA · v0.2.2 便携包重打包与验收记录（2026-12-31）

> 对应计划：`docs/release-audit-v021-fix-plan-2026-12-31.md` T4 / T6。
> 目的：留档 v0.2.2 Windows 便携包的构建身份、校验值与自动化验收结果。
> 人工目视项（GUI 四步分析、PNG/CSV 导出）仍待人工执行并在本文件末尾补记。

## 1. 构建

| 项 | 值 |
|---|---|
| 命令 | `D:/Tools/pyvenv/Scripts/python.exe -u data-raw/tools/build_app.py --force --build-root D:/tcmnetpharma-build-v022` |
| 环境 | R 4.6.1 · RDesk 1.0.7 · Rtools45（`--probe-rtools` FOUND）· Python 3.13（`D:/Tools/pyvenv`）· Windows 11 |
| build_id | `20261231T081139Z-285a467` |
| git_commit | `285a467`（`docs(pkg-docs): 同步 exe-bundle 的 P2 增量`） |
| 版本 / 数据版本 | `0.2.2` / `TCMNP_1.3.0_2026-10-21` |
| source_md5 | `307c6fd73bb2511a0400f2b1b5b363dd`（202 files） |
| app_source_md5 | `211b1d8c2e674aa766cfb2c41413ff08`（32 files） |
| 流水线 | build → unpack → patch → verify → repack 全阶段完成（`BUILD_EXIT:0`，约 12 分钟） |

启动前修正两处：

- `gui-app/DESCRIPTION`：`Version: 0.2.1` → `0.2.2`（build_app 版本漂移 fail-fast 拦下）。
- `TCMNP-main/inst/pkg-docs/{使用说明,数据来源与许可}.txt`：同步 `data-raw/exe-bundle/` 的 P2 增量（commit `285a467`），否则打包读 pkg-docs 会缺 SmartScreen / R 运行时来源 / ETCM2 † / 许可叠加四段。

> 版本锚点说明：签名 tag `v0.2.2` = `ab59a0c`（不重打）；便携包构建取 main 的 `285a467`（仅多一个文档同步提交）。薄源码快照见 `artifacts/ownership/MANIFEST-software-0.2.2.txt`。

## 2. 产物与校验值

| 文件 | 大小 | SHA-256 |
|---|---|---|
| `tcmnetpharma-0.2.2-windows-final.zip` | 586,526,178 B | `7b7a7a1335429b78a7f77b7a408caf803e2fde1aecd45e0f6da5a8993c25addd` |
| `.zip.001` – `.zip.006` | 各 83,886,080 B | 见 `SHA256SUMS.txt` |
| `.zip.007` | 83,209,698 B | 见 `SHA256SUMS.txt` |
| `merge-parts.bat` | 2,949 B | `979f97ffff471afaf8a958256d999428e306e5f9bf2f87120fea4e9c04f88dff` |
| `SHA256SUMS.txt` | 943 B（9 行：7 分片 + 整包 + bat） | `faed506e2765b02ea1a11fa1b2d83cc2a01fd851dbce570e7522573bb61db8c8` |
| `SHA256SUMS.txt.sig` | 294 B | `2c633397a0fa811e3b29f03e604855cd05bcce707c78a9e424eedf5205b986b7` |

- `sha256sum -c SHA256SUMS.txt`（分片 + bat）：**全部 OK**；整包哈希与 `SHA256SUMS.txt` 第 8 行一致。
- `SHA256SUMS.txt.sig` 用 SSH ED25519（`SHA256:VyyvgGBq0+hl…`）签名，`ssh-keygen -Y verify`：**Good "file" signature**。
- 合并脚本 `merge-parts.bat` 生成器为 `tools/split-release.ps1`（CRLF / 纯 ASCII，缺片或校验不符会 exit 1/2 并 pause）。

生成命令：

```powershell
powershell -ExecutionPolicy Bypass -File TCMNP-main/tools/split-release.ps1 `
  -ZipPath D:/tcmnetpharma-build-v022/dist/tcmnetpharma-0.2.2-windows-final.zip `
  -OutDir  D:/tcmnetpharma-build-v022/dist-gitee `
  -SignKey C:/Users/12439/.ssh/id_ed25519
```

## 3. 自动化校验

### 3.1 独立产物校验 `data-raw/tools/verify_final_zip.py`

直接读 `-final.zip` 字节，不信任构建自报。结果：**检查项 57 · FAIL 0 · WARN 0 · 全绿**。

含：三闸必需文件（runtime / packages / app 各 13–14 项）、GUI 内容指纹、历史死入口、async 依赖、cli-exit-fix 注入、包体 559.4 MB、19 张 parquet、herb 实体层与溯源表行数、疾病本体映射等。

### 3.2 干净机验收脚本 `TCMNP-main/tools/verify-exe-clean-env.ps1`

对**从 final zip 解压出的目录**运行（`-SkipCleanEnvCheck -LaunchGui`；本机为开发机，非干净机）：

| Step | 结果 | 说明 |
|---|---|---|
| S1 | WARN | stale env var `R_LIBS_USER`（开发机残留环境变量，`-SkipCleanEnvCheck` 放行） |
| S2 | SKIP | 未传 `-ReleaseDir`（分片哈希另行用 `sha256sum -c` 已验） |
| S3 | **PASS ×3** | 14 个必需文件齐全；19 张 parquet 全在且非空；4 份声明/页面文件内容检查通过（**S3 零 WARN**） |
| S4 | PASS | 包内 R 运行时无头冒烟：`library()` + extdata + `disease_target` OK（rows=2505, build_id=20261231T081139Z-285a467） |
| S5 | PASS | 启动 `tcmnetpharma.exe` 后进程存活 20 s（pid 27864，测试后已结束进程）；窗口目视仍待人工 |

完整报告：`logs/qa-v022/acceptance-report-20261231-162923.md`。

### 3.3 数据与声明抽样

- 19 张 parquet 的 SHA-256 与 `TCMNP-main/tools/data-sha256sums.txt` 逐条比对：**19/19 OK**。
- `使用说明.txt`（4,464 B）：版本 0.2.2；含 SmartScreen 未签名提示（「更多信息 → 仍要运行」）；含内嵌 R 4.6.1 源码地址与 COPYING/AUTHORS 位置。
- `数据来源与许可.txt`（5,862 B）：版本 0.2.2；含 ETCM2 † 脚注（2026-12-31 条款核查）与「六、许可如何叠加」。
- `CITATION.txt`（1,764 B）：双概念 DOI（`23688902` / `23681366`）。
- `packages/library/tcmnetpharma/DESCRIPTION`：`Version: 0.2.2`。
- `BUILD-INFO.txt` + `20261231T081139Z-285a467.json`：`version=0.2.2`、`git_commit=285a467`、`app_source_md5` 存在；无盘符路径 / `Users/` 泄漏。

## 4. 待人工完成（不阻断本记录）

- [ ] 双击 `tcmnetpharma.exe` 目视 GUI 窗口正常（无占位页）
- [ ] 四步分析：数据查询（如「麻黄」）→ 交集靶点 → 功能富集（GO/Reactome/WikiPathways，离线）→ 网络拓扑出图
- [ ] 导出 PNG 与 CSV 并打开确认

（自动化部分在开发机上通过 `-SkipCleanEnvCheck` 运行；正式「干净机」验收需在第二台无 R 机器上重跑同一脚本。）
