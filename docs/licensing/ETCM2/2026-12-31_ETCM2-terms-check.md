# ETCM2 使用/再分发条款核查存档（2026-12-31）

- 核查对象：ETCM2（The Encyclopedia of Traditional Chinese Medicine 2.0）站点 `http://www.tcmip.cn/ETCM2/front/#/`
- 核查目的：v0.2.1 发行审核报告 P2-1 —— 本包 19 张 parquet 中含 ETCM2 派生表（4 张），此前仅在《数据来源与许可》中写「注册使用」，缺少**书面条款依据**。
- 核查人：Zeta（工作区为 `D:/update new R`）；方式：站点页面抓取 + 前端 JS 静态检索 + 接口探测 + 对照 ETCM 1.0 站点。

## 一、结论

1. **ETCM2 站点没有公开的独立使用条款/再分发条款文本。** 全站前端 JS（5.87 MB）与全部 17 个懒加载分块中，`使用协议 / 用户协议 / 条款 / 许可 / 免责 / 声明 / 隐私 / 同意 / academic / license / privacy` 等关键词 **0 命中**；唯一的条款入口在**注册表单**里。
2. 注册表单的条款勾选项为：`*Terms and conditions` 链接 + `Agree` 复选框；该链接指向 **`https://docs.cmnpd.org/terms-and-conditions`**，页面标题为 **"Terms and Conditions | CMNPD Interface Documentation"**，正文许可是针对 **CMNPD（海洋天然产物数据库）** 数据的 CC BY-NC-SA 4.0，引用的是 CMNPD 论文（Lyu et al. 2021, NAR）。该文档站 `llms.txt` 列出的 9 个页面全部属 CMNPD，全文检索 `ETCM / TCMIP / Chinese medicine` **0 命中**。→ **不是 ETCM2 的条款**，属模板/同门平台链接复用。
3. 站点「Help」页签是空壳：接口 `GET http://www.tcmip.cn:18124/home/help/` 返回 `{"code": 1, "msg": "查看成功", "data": []}`，无任何帮助/声明条目。
4. 对照：**ETCM 1.0 站点**（`http://www.tcmip.cn/ETCM/`）首页明文写有：
   > "ETCM is free for academic use and the data can be conveniently exported."
   ETCM2 站点**没有**对应表述；`docs.tcmip.cn` 访问返回 `502 Bad Gateway`（无独立文档站）。
5. 结论定性：**「注册使用」只能证明 ETCM2 需注册登录后使用，不能推出「允许再分发派生表」**。当前随包分发 4 张 ETCM2 派生表（`etcm2_herb_property` / `etcm2_mol_adme` / `etcm2_herb_target` / `etcm2_disease_gene`）在书面依据上仍是缺口，需向作者取得许可或保持现状并明示风险。

## 二、证据链（文件与哈希）

| 证据 | 文件 | SHA-256 |
|---|---|---|
| CMNPD 条款页截图（无头 Edge，1400×900，2026-12-31 12:24） | `2026-12-31_cmnpd-terms-page.png` | `3669b742…f612969c` |
| CMNPD 条款页 Markdown 原文（`docs.cmnpd.org/terms-and-conditions.md`） | `2026-12-31_cmnpd-terms-and-conditions.md` | `f18cf3ed…4f20a1` |
| ETCM2 首页 HTML（SPA 壳，1,495 B） | `raw/etcm2_index.html` | `1221dc80…f68a5b1e` |
| ETCM2 `app.js` 注册表单条款勾选片段 | `raw/etcm2-appjs-register-terms-snippet.txt` | `7ce3e5cc…db4aa86` |
| ETCM 1.0 首页 HTML（含 "free for academic use"） | `raw/etcm1.html` | `b9ea4bb5…24a7608` |
| docs.cmnpd.org 页面清单 `llms.txt`（仅 CMNPD） | `raw/llms.txt` | `4876a495…5cdf1f` |

### 关键片段（app.js，注册表单）

```js
n("span",[n("a",{attrs:{href:"https://docs.cmnpd.org/terms-and-conditions",target:"_blank"}},
  [n("span",{staticStyle:{color:"red"}},[e._v("*")]),
   e._v("Terms and conditions\n        ")])]),
e._v("\n        "),
n("el-checkbox",{model:{value:e.form.checked,...}},[e._v("Agree")])
```

### CMNPD 条款页正文要点（`2026-12-31_cmnpd-terms-and-conditions.md`）

- 「Data Licensing」：*The CMNPD data is made available under a Creative Commons Attribution-NonCommercial-ShareAlike 4.0 International license.*
- 「Cite Us」：Lyu C, et al. CMNPD: a comprehensive marine natural products database…, NAR 2021, 49(D1):D509–D515. doi:10.1093/nar/gkaa763
- 全文未出现 ETCM / TCMIP 字样。

## 三、未核实项（不得据此下结论）

- ETCM2 论文（Zhang Y, et al. *Acta Pharm Sin B* 2023;13(6)，PMID 37425046 / PMC10326295）正文的 Data availability 段：Europe PMC `fullTextXML` 端点当日返回 500，未取到原文。Europe PMC 元数据仅显示**文章**许可为 `CC BY-NC-ND`（不是数据许可）。
- 站点是否在注册/登录后另有条款页面：未注册账号，未核实；据公开可得的 17 个前端分块与接口探测，未发现该内容。

## 四、建议动作（交 boss 拍板）

| # | 动作 | 说明 |
|---|---|---|
| 1 | 向通讯作者发书面许可请求 | 通讯作者：许海玉（Hai-Yu Xu），邮箱 `hyxu@icmm.ac.cn`（来源：NGDC 数据库卡片 `ngdc.cncb.ac.cn/databasecommons/database/id/6146`）。草稿见下 |
| 2 | 桌面口径保持现状 + 明示风险 | 随包声明《数据来源与许可》已新增 `†` 脚注（2026-12-31）：写明站点无公开书面条款、仅分发派生表、需许可请联系作者 |
| 3 | 备选方案 | 若作者回信不允许再分发：从包内撤下 4 张 ETCM2 派生表（改由用户自行注册获取），代价是性味归经补缺与 ADME 参考表缺失 |

### 附：许可请求邮件草稿（英文，待 boss 润色/发送）

> Subject: Permission request — reuse of derived tables from ETCM 2.0 in open-source R package tcmnetpharma
>
> Dear Prof. Xu and ETCM team,
>
> We are developing `tcmnetpharma`, an open-source R package (GPL-3) for TCM network pharmacology, distributed with a runtime dataset under CC BY-NC-SA 4.0 (Zenodo doi:10.5281/zenodo.23681366). The dataset contains four **derived** tables built from ETCM 2.0 (herb properties, herb–target pairs, disease–gene pairs, ingredient ADME descriptors), merged and key-normalised with other public sources.
>
> We could not find a public terms-of-use statement or licence on the ETCM 2.0 website (`http://www.tcmip.cn/ETCM2/`). Could you kindly confirm whether redistribution of these derived tables for academic, non-commercial use is permitted, or let us know the conditions you require (e.g. citation, registration, written permission)?
>
> We will cite Zhang et al. (2023, Acta Pharm Sin B) and follow any conditions you specify. Thank you very much for your time.
>
> Best regards,
> JianXiao Zheng
> Haihe Laboratory of Modern Chinese Medicine, Tianjin University of Traditional Chinese Medicine
