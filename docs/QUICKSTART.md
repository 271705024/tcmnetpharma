# 快速开始（R 用户 · 5 分钟）

> 面向会一点 R 的使用者。不想写代码的读者 → 看 [`USER-GUIDE.md`](USER-GUIDE.md)（Windows 图形界面手册）。
> 本文所有调用均取自包内帮助页的示例，可逐段复制执行。

---

## 0. 先拉数据，再装包

```bash
# 首次：在包源码根目录执行，拉运行时数据（19 个 parquet，约 183 MB）
# 支持 SHA-256 校验、完整跳过与断点续传；弱网重跑即可恢复
Rscript tools/fetch-data.R
R CMD build .
R CMD INSTALL tcmnetpharma_0.2.1.tar.gz
```

```r
# 上面 bash 块已完成安装；若要在 R 会话内单独安装，用下面这行
install.packages("tcmnetpharma_0.2.1.tar.gz", repos = NULL, type = "source")
library(tcmnetpharma)
```

运行时数据已外置、不随 git 入库（Windows 便携版已内置）；拉取完成后**分析时不联网**。只有 KEGG 维度需要联网（本包不分发 KEGG，见文末）。

---

## 1. 四步走完一次完整分析

### 第一步 · 取数据：某味药有哪些成分、打哪些靶点

```r
hit_herb <- herb_target("麻黄", type = "Herb_cn_name")
head(hit_herb)
#   herb molecule_id molecule          target    adme
# 1 麻黄     MOL000098  quercetin        PTGS2      ok
# ...
```

- `type` 仅支持 `Herb_cn_name`（中文名）与 `Herb_name_pin_yin`（拼音键，无空格连写如 `mahuang`，也兼容 `ma huang` 带空格写法并自动归一化）；不支持 `herb_id`（需按 ID 关联请查 `herb_key_map.parquet`）；
- `adme` 列：`ok` = 过 OB/DL 阈值，`no_adme` = 源侧无 ADME 数据但**保留**（2026-09-28「尽量全」口径）。要旧的严格口径传 `include_missing = FALSE`。

### 第二步 · 交集：药和病的共同靶点

```r
hit <- tcm_intersect_target("麻黄", "Asthma")
head(hit)
#   target_symbol   herb n_molecule disease_score ...
```

返回按 `disease_score` 与 `n_molecule` 双降序；`target_symbol` 就是下一步要喂的基因。

### 第三步 · 富集：这些靶点在干什么

```r
res <- tcm_enrich(hit$target_symbol, keytype = "SYMBOL", species = "human")
names(res)          # "go" "reactome" "wikipathways"（只保留非空结果）
bar_plot(res$wikipathways, top = 10)
dot_plot(res$go, top = 10)
```

**离线三维**：GO（BP/CC/MF）+ Reactome + WikiPathways，全部随包，装上即跑、结果可复现（数据版本锁定）。

### 第四步 · 拓扑与网络：找核心靶点、画图

```r
net <- tcm_net(hit_herb, view = "cluster", style = "journal")   # 成分-靶点网络
tcm_centrality(hit_herb, top_n = 10)                            # 度/介数等中心性排名
tcm_modules(hit_herb, algorithm = "louvain")                    # 模块划分
tcm_ppi(hit$target_symbol, min_score = 700) |> ppi_plot(view = "hub")
```

- 网络的 `view` 是**数据轴**（`overview` / `cluster` / `hub`），`style` 是**外观轴**（`default` / `journal` / `cytoscape` / `presentation`）——两者正交，共 **12 种组合**都可用。（`minimal` 仅实现于 `ppi_plot()`，不是 `tcm_net()` 的 style。）
- `tcm_ppi()` 的 `min_score`：700 high / 400 medium / 150 low（STRING 置信度）。

---

## 2. 图形界面（不想写代码）

Windows 便携版（`tcmnetpharma.exe`）封装了同样的四步流程，双击即用。操作说明见
[`USER-GUIDE.md`](USER-GUIDE.md)；安装包发布渠道见仓库 Releases。

---

## 3. 常见坑

| 现象 | 原因与解法 |
|---|---|
| `herb_target("麻黄")` 查不到 | 药名写法不在库里。先 `molecule_serch()` / `herb_target(..., type = "Herb_name_pin_yin")` 试拼音键；`resolve_herb = TRUE` 走别名解析 |
| 富集报 "no significant" | 输入基因太少或阈值太严。放宽 `pvalueCutoff` / `qvalueCutoff`，或 `minGSSize` |
| 想要 KEGG 通路 | 接口内置、数据不随包分发：`tcm_enrich(hit$target_symbol, ont = "KEGG")` 会联网抓取（首次较慢，之后走本地缓存 30 天），返回对象带 `attr(x, "kegg_snapshot")` 记录快照日期，写论文时请报告该日期。也可自行 `clusterProfiler::enrichKEGG()`，返回值同样能喂给 `bar_plot()` / `pathway_cirplot()` |
| 装包时报找不到 `inst/extdata/*.parquet` | 运行时数据未拉取，先跑 `Rscript tools/fetch-data.R` |
| 传入空向量报 `` `herb` is empty `` / `` `gene` is empty after removing NA/duplicates `` | 刻意的参数校验契约（显式 error，不静默返回空结果）：`tcm_intersect_target()` 要求 `herb` 非空、`tcm_enrich()` 要求去除 NA/重复后 `gene` 非空，传入至少一个有效输入即可 |
| 想换数据源（内网镜像） | `export TCMNETPHARMA_DATA_URL="https://<mirror>/tcmnetpharma-data"` 后再跑拉取脚本 |

---

## 4. 数据与引用

- 逐表行数、列语义、QC 分层、已知数据特征 → [`../inst/extdata/DATA-README.md`](../inst/extdata/DATA-README.md)
- 数据版本 `TCMNP_1.3.0_2026-10-21`，数据集 DOI **`10.5281/zenodo.23681366`**
- 论文引用格式见仓库根目录 `CITATION.cff`；**上游各源须同时引用**（清单见 DATA-README §来源与许可）
