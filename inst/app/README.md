# inst/app — Shiny 前端源码（随包 GUI）

本目录是 Windows 便携版（exe）所带 Shiny 前端的**公开源码**，与 `tools/` 打包流水线
从同一份构建，解决 v0.2.1 审核报告（P3）指出的「zip 中 app 源码不在公开仓库、
无法从 git 验证其与发布提交对应关系」的溯源缺口。

## 结构

| 文件/目录 | 说明 |
|---|---|
| `app.R` | Shiny 入口 |
| `R/adapter.R` | IPC 适配层（exe ↔ R） |
| `R/server.R` | Shiny 服务端逻辑 |
| `R/export_html.R` / `R/log.R` / `R/query-args.R` | 导出 / 日志 / 查询参数 |
| `R/result-cache.R` | 大结果缓存（拓扑/网络全量数据按引用传递） |
| `data/mol_name_alias.csv` | 中药名称别名表（UI 层） |
| `www/` | 前端静态资源（css/js/index.html） |
| `tests/` | GUI 层测试（adapter/alias/enrich/export/IPC 契约等） |

## 与发行包的差异（已知且预期）

发行包解压后 `app/www/rdesk.js` **不在本目录**：该文件由打包流水线在封装阶段由
`rdesk-launcher.exe` 运行时生成（桌面壳 IPC 注入），不是手写源码。
除此之外，`inst/app/` 与发行包内 `app/` 逐字节一致（打包幂等复制）。

## 版本对应

- v0.2.2 起随包 app 源码即本目录内容；`BUILD-INFO.json` 将携带 `app_source_sha256`
  （本目录全部文件的确定性 SHA-256 清单），由 `build_app.py` 在打包时写入。
- v0.2.1 及更早版本的 app 源码未入仓（历史缺口，见审核报告 P3）。
