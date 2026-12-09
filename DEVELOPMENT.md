# 田间记录本生成及数据分析系统 - 技术文档

## 项目概述

基于 R Shiny 的大豆育种试验 Web 应用，覆盖三个子系统：

| 子系统 | 位置 | 职责 |
|--------|------|------|
| **记录本** | `shared/mod_*.R` | 试验数据录入 → 田间种植计划 → Excel 记录本 |
| **分析管线** | `shared/analysis/` | 田间记录 → 统计/筛选/图表 → 数据表 + 报告 |
| **报告生成器** | `shared/analysis/report_*.R` | 管线结果 + 人工叙述 → 试验报告 Markdown |

两者**同源同口径**：`scripts/analyze_trial.R`（CLI）、
`scripts/build_trial_report.R`（报告 CLI）走的是同一个 `analysis_run()`。

> ⚠️ **全局铁律：产量数字一律来自管线，禁止手算。**
> 亩产、增产率、位次、晋级名单、优良组合/亲本统计必须是 `run_analysis()` 的输出。
> 对照离群剔除（1.5×IQR）、两套增产基准、位次阈值、倒伏排除这四件事只在管线里
> 有统一实现，手算的结果与报告、应用界面、导出表全都对不上。

### 三种记录本类型

| 类型 | 模块 | 数据来源 | 核心函数 |
|------|------|----------|----------|
| 群体记录本 | mod_population | 上代种植计划（群体） | get_population() → planting() |
| 单株记录本 | mod_plant | 群体数据 | get_plant() → planting() |
| 株行记录本 | mod_line_selection | 单株 planting 结果 | get_line() → planting() |
| 产比记录本 | mod_yield_test | 杂交组合数据 | get_primary() → planting() |

---

## 目录结构

```
book_plot/
├── app.R                       # 主程序（Shiny UI + server）
├── run.sh                      # 启动脚本
├── migrate_designplot_schema.R # 数据库迁移脚本
├── shared/
│   ├── helpers.R               # 共享辅助函数（含 defaultDbPath()）
│   ├── db_persistence.R        # SQLite 持久化（1434 行）
│   ├── field_constants.R       # 字段常量
│   ├── mod_experiments.R       # 试验管理模块（含集中分析入口）
│   ├── mod_line_selection.R    # 株行记录本模块
│   ├── mod_plant.R             # 单株记录本模块
│   ├── mod_population.R        # 群体记录本模块
│   ├── mod_yield_test.R        # 产比记录本模块
│   ├── mod_analysis.R          # 分析模块（Shiny 入口 + Excel/HTML 导出）
│   ├── mod_analysis_result.R   # 分析结果渲染（共享模块，按类型分派产比/群体/株行 tab）
│   ├── mod_settings.R          # E智导入模块
│   ├── mod_regional_import.R   # 其它试验导入模块
│   ├── mod_other_analysis.R    # 其它试验分析模块
│   ├── import_traits.R         # E智性状导入
│   ├── import_regional.R       # 区域试验导入
│   ├── db_other_trials.R       # 其它试验库持久化
│   ├── other_trials_loader.R   # 外部试验 → 主管线列结构翻译层
│   ├── analysis/               # 分析管线 + 报告生成器（24 个 .R）
│   └── designplot/             # 田间种植图（app.R 中已加载，2026-11-29 恢复）
├── scripts/                    # 命令行入口
├── 报告配置/trials/            # 试验级 yaml 配置
├── .dsh/skills/                # 项目 Skill（book-plot / trial-report-writer）
├── data/                       # SQLite 数据库（只读）
├── 分析输出/                    # 管线与报告产物（gitignored）
└── www/                        # 静态资源
```

---

# 第一部分：记录本子系统

## 核心数据流程

### 1. 群体记录本流程

```
上传Excel → rv$materials → 世代筛选 → get_population()
                                        ↓
                                  mydata (升级后)
                                        ↓
                                  planting()
                                        ↓
                                  planted_loc
                                        ↓
                                  合并字段（merge）
                                        ↓
                                  计算 rows/line_number
                                        ↓
                                  输出记录本
```

### 2. 数据字段说明

#### 上传数据必需字段

| 字段 | 说明 | 适用于 |
|------|------|--------|
| name | 材料名称 | 全部 |
| ma | 母本 | 全部 |
| pa | 父本 | 全部 |
| f | 世代 | 群体 |
| stageid | 阶段ID | 全部 |
| new_rows | 种植行数 | 群体 |
| next_stage | 下一阶段 | 群体 |

#### planting() 输出字段

| 字段 | 说明 |
|------|------|
| fieldid | 田间ID |
| id | 材料ID |
| name | 材料名称 |
| ma / pa | 母本 / 父本 |
| source | 来源（原始name） |
| rows | 种植行数 |
| line_number | 行号范围（如"1-4"） |
| is_ck | 是否对照行（1=对照，0=材料） |
| place | 试验地点 |
| rp | 重复号 |

---

## planting() 参数说明

| 参数 | 说明 | 默认值 | 适用 |
|------|------|--------|------|
| ck | 对照品种（空格分隔多个） | NULL | 全部 |
| interval | 对照间隔数 | 999（不起作用） | 全部 |
| ck_rows | 对照行数 | 4 | 群体 |
| rows | 材料种植行数 | 4 | 产比 |
| rp | 重复数 | 1 | 全部 |
| digits | 编号位数 | 3 | 全部 |
| prefix | 材料前缀 | "N25F2P" | 群体 |
| location | 试验地点 | "安徽宿州" | 全部 |
| ckfixed | 对照是否固定 | TRUE | 全部 |
| startN | 起始编号 | 1 | 全部 |

---

## 核心函数调用

### get_population()

```r
mydata <- get_population(mydata)
```

- 功能：升级群体到下一阶段
- 输入：包含 `name`, `next_stage`, `f`, `ma`, `pa` 等字段的数据框
- 输出：新数据框，`source` 保存原始 `name`，`f` 加1

### planting()

```r
planted <- mydata %>% planting(
  interval = 19,
  s_prefix = "GC",
  place = "安徽宿州",
  rp = 2,
  digits = 3,
  ck = c("冀豆12", "冀豆17"),
  ckfixed = TRUE,
  restartfid = TRUE,
  startN = 1
)
```

- 功能：生成田间种植计划
- 输入：材料数据框
- 输出：包含种植计划的数据框，自动插入对照行

---

# 第二部分：分析管线

## 统一入口 `analysis_run()`

`shared/analysis/analysis_module.R` 是管线的唯一入口，三个调用方共用：

```r
analysis_run(
  experiment_id    = "YIELD_20260527153649_1915",
  module_type      = "yield_test",   # yield_test / population / line_selection
  db_path          = defaultDbPath(),
  out_dir          = NULL,           # 默认 分析输出/<试验ID>_<类型>
  screening_params = NULL,           # list(rank_threshold_select=..., ...)
  place            = NULL,           # 只分析某地点
  zip_output       = TRUE,
  save_artifacts   = TRUE
)
```

返回 `list(result, out_dir, files, messages)`。

### 处理链路

```
analysis_load_trial()      读库 → 拼音列名数据框
  ├─ OT_ 前缀 → other_trials_loader.R 翻译层（外部试验表结构不同）
  └─ 常规 → getYieldTestFieldRecord() 等
      ↓
[place 过滤]               ← 必须在推导列计算之前，否则位次口径不是单点口径
      ↓
soyplant::run_analysis()   核心计算（外部包）
      ↓
[重跑筛选]                  可选：analyze_screening() 覆盖晋级/淘汰/雷达图
      ↓
save_analysis_artifacts()  落盘图表 + 数据表 + Markdown/HTML/Excel
```

### 关键设计：place 过滤的时机

`place` 过滤**必须在 `run_analysis()` 之前**做。推导列（亩产 / 增产率 / 位次）
只在该地点内计算，与「该地点单做单点试验」同口径。若在推导列之后再过滤，
位次仍是全试验口径，跨点比较就是错的。

---

## 口径规则（管线内唯一实现）

| 规则 | 实现 | 说明 |
|------|------|------|
| 对照离群剔除 | 1.5×IQR | 有效对照数随之变化，报告里要交代 |
| 增产基准 A | 较临近对照 | 最近邻对照小区 |
| 增产基准 B | 较平均对照 | 有效对照均值 |
| 默认晋级阈值 | `ceiling(0.25 × 参试材料数)` | 对照小区不计入分母 |
| 晋级判定 | 两套位次 AND + 并列 + 倒伏排除 | 阈值 ≠ 晋级份数，实测约 0.67~0.90 倍 |
| 对照基准分组 | 按 `(place, rp)` 分组各算各的 | 多重复的增产率不可横向比 |
| 性状分离 | `99-分离` 编码 **OR** 田间备关键字 | 两个判据，缺一不可 |

### 两条容易忽略的分歧

1. **晋级阈值 ≠ 晋级份数**。AND 逻辑 + 并列 + 倒伏排除三重折损。
2. **管线按行数算份数，报告按去重 stageid 算**。两重复试验行数 = 份数 × 2，
   管线默认阈值会大一倍。报告口径按份数算，两者差异要在正文写明。

---

## 产物布局

```
分析输出/<试验ID>_<类型>/
├── 图表/      16 张（单点产比体裁）；多点试验另有按品种/按地点展开的辅助图
├── 数据表/    yield_ranking / promoted / eliminated / cross_stats /
│              parent_stats / overview / yield_stats / growth_stats / increase_stats
├── 分析报告.md / .html / .xlsx / .zip
└── 报告/      （由报告生成器写入）
    ├── 试验报告.md
    ├── 叙述.md        ← 唯一人工输入
    ├── 事实卡.md
    ├── slots.json
    ├── manifest.yml
    └── 试验报告_images/
```

`RPT_PLOT_REGISTRY`（`report_rules.R`）登记 19 个潜在图块 ↔ PNG 文件名 ↔ 依赖字段。
分诊单元与落盘的 PNG 一一对应，**判据全部来自数据，不需要逐张打开 PNG 看**。

---

# 第三部分：报告生成器

## 分层架构

| 层 | 文件 | 职责 |
|----|------|------|
| 规则源 | `report_rules.R` | 口径判据的**单一真相源**：谓词 + 措辞 + 注模板 |
| 判定 | `report_preflight.R` | 逐条判定，分 blocker / warn / info 三级落位 |
| 事实 | `report_blocks.R` / `report_stats.R` | `rpt_derive_facts()` 派生事实卡；`rpt_check_narrative_numbers()` 校验叙述数字 |
| 渲染 | `report_blocks.R` | 每个表/图块的渲染实现 |
| 装配 | `report_assemble.R` | 块 → 叙述 → 交叉引用 → 事实，插值成文 |
| 校验 | `report_check.R` | 交付自检器（约 74 项），只依赖 base R |
| 编排 | `report_templates/{primary,multi_site}.yml` | 表/图顺序与编号的唯一真相源 |
| 节模板 | `report_templates/sections/` | 逐节 Markdown 模板（含 `multi_site/` 同名节覆盖） |

### 三级判定

| 级别 | 后果 |
|------|------|
| **blocker** | 核心口径不成立 ⇒ `ok = FALSE`，生成器不产出交付件、退出码 1 |
| **warn** | 口径有瑕疵但可交付 ⇒ 正文/附录自动插披露句 |
| **info** | 读者需要知道的细节 ⇒ 自动写进表图下的「注：」 |

### 编号规则：前缀随小节走

表/图编号前缀取**报告小节号**（§七 的小节 `7.x` → 前缀 `7`），所以正文是
`表 7-1`…`表 7-9`、`图 7-1`…`图 7-13`；附录用 `表 A-x`。

真源 = 模板 yml 每个块的 `section:` 字段，解析函数 `rpt_section_stage()`
（在 `report_assemble.R`）。模板里的 `stage_no`（产比 4 / 多点 5）**只作兜底默认值**。

> ⚠️ 这是 2026-10-30 的框架调整。旧文档/skill 里「图 4-1 开头」的说法已过时。

### 叙述侧车（唯一人工输入）

- 路径：`分析输出/<试验ID>_<类型>/报告/叙述.md`
- 格式：按 `## <名称>` 段落填，与报告里的留白一一对应
- 生成器**只读不覆盖**；缺省段落保留 `<<名称>>` 留白
- 数字校验：`rpt_check_narrative_numbers()` 把叙述里的计数量与管线实算值逐条比对，
  对不上就以 `narrative_number_mismatch`（blocker）挡住交付

可校验的 9 个口径：参试材料份数、对照小区数、小区总数、有产量小区数、晋级材料份数、
杂交组合数、区组数、重复次数、小区面积。

> ⚠️ 校验不到 ≠ 校验通过。叙述里这些数字必须写成能识别的总量表述
> （「共 400 个小区」✅ /「小区总数 400」❌）。
> ⚠️ **别在叙述里写「每 20 个小区设 1 个对照小区」**——里面的 `1` 是对照间隔，
> 不是对照小区数。

---

## 两种体裁

| 项 | 初级产比（primary） | 多点鉴定（multi_site） |
|---|---|---|
| 晋级判定 | 较临近对照位次 **与** 较平均对照位次 同时 ≤ 阈值 | 每点前 `pct` 入围 **且** 在 ≥`min_hit_rate` 的点入围 |
| 参数来源 | 命令行 `--rank` | yaml `screening.pct` / `screening.min_hit_rate` |
| 小区级淘汰 | 倒伏排除、分离选单株 | **不做** |
| 敏感性表 | 晋级位次阈值敏感性 | 多点晋级口径敏感性 |
| 模板 | `primary.yml` + `sections/` | `multi_site.yml` + `sections/multi_site/` |

**单点节模板不可复用给多点** —— §四 的「区组 / 每 N 小区 1 个对照」在多点是错的
（多点 `blocks` = 试点数）。

多点体裁由配置项 `screening.mode: multi_site` 触发，流程：

```
管线跑完（单点口径）
  ↓
analyze_multi_site_screening()  覆盖 promoted / eliminated / screening_summary
  ↓
重出 Excel                     ← 必须！否则 Excel 晋级清单与报告口径打架
  ↓
进入装配
```

> ⚠️ **覆盖 `screening_summary` 是必须的**：`compute_report_stats()` 的 `promoted_n`
> 读的是它，不是 `tables$promoted`。只换 `promoted` 会导致事实卡仍显示旧数。

---

## 试验级配置（`报告配置/trials/*.yaml`）

```yaml
trial_no: N-4.2
experiment_id: YIELD_20260527153649_1915
stage_no: 4
体裁: 常规-初级产比
地点: 宿州
year: 2026
field_notes_md: ~/GitHub/Obsidian/.../田间调查评价时间线.md
sop_source: ../2026年试验方案/2026年黄淮海大豆育种站试验方案-SOP.md
design:
  ck_variety: 中黄301
  ck_interval: 20
  n_reps: 1
  blocks: 20
  arrangement: 间比法顺序排列
  plot_area_m2: 9.6
sop_confirmed: false
```

多点体裁额外加：

```yaml
template: multi_site
screening:
  mode: multi_site
  pct: 0.25
  min_hit_rate: 0.7
```

---

## 命令行入口

```bash
# 分析管线
Rscript scripts/analyze_trial.R --list
Rscript scripts/analyze_trial.R --exp <试验ID> --out "分析输出/<试验编号>"
Rscript scripts/analyze_trial.R --exp <试验ID> --json --json-out /tmp/x.json
Rscript scripts/analyze_trial.R --exp <试验ID> --place 安徽宿州

# 报告生成器
Rscript scripts/build_trial_report.R --list
Rscript scripts/build_trial_report.R --trial N-4.2 --rank 100
Rscript scripts/build_trial_report.R --trial N-4.2 --preflight-only
Rscript scripts/build_trial_report.R --trial N-4.2 --skeleton-only
Rscript scripts/build_trial_report.R --trial N-4.2 --to-vault --force

# 交付自检
Rscript scripts/check_trial_report.R "<报告.md>" [--json] [--strict]

# 口径规则表漂移检查
Rscript scripts/export_report_rules_md.R --check
```

> **注意**：`--json` 输出约 190 KB（含全部名单），务必 `--json-out` 落文件再 grep，
> 不要整份塞进上下文。

### 报告生成器的两条硬约束

1. **全程在进程内吃 `result$tables`**，不做 CSV 往返 —— 避免中间产物的口径漂移。
2. **叙述侧车只创建不覆盖**；vault 目标非空默认拒绝（需 `--force`）。

---

# 常见问题与解决方案

## 记录本子系统

### 1. merge 覆盖 is_ck

**现象：** 加对照后所有行的 is_ck 都变成 1
**原因：** `merge(all.x = TRUE)` 用 NA 行做匹配，会覆盖同名列
**解决：** merge 前保存 `original_is_ck`，merge 后恢复

```r
original_is_ck <- planted_loc$is_ck
planted_loc <- merge(planted_loc, mydata[, c(merge_keys, extra_cols), drop = FALSE],
                     by = merge_keys, all.x = TRUE, sort = FALSE)
planted_loc$is_ck <- original_is_ck
```

### 2. new_rows 过滤无效

**现象：** `new_rows > 0` 的过滤没有生效
**原因：** 先把 `<=0` 替换成 1，再做过滤 ⇒ 过滤条件失效
**解决：** 先过滤，再替换

```r
# 错误：
.new_rows_vec[is.na(x) | x <= 0] <- 1  # 先替换
mydata <- mydata[x > 0, ]               # 过滤失效

# 正确：
valid_mask <- !is.na(x) & x > 0        # 先过滤
mydata <- mydata[valid_mask, ]
.new_rows_vec <- .new_rows_vec[valid_mask]
```

### 3. is_ck 是浮点数

**现象：** is_ck 显示为 1.0、0.0 而不是 1、0
**解决：** 用整数 `ifelse(is.na(x), 0L, 1L)`

### 4. 88 个性状列丢失

**现象：** 生成的田试记录中没有 88 个性状列
**原因：** soyplant 各函数列保留行为不同 ——

| 函数 | 行处理方式 | 列保留 |
|------|-----------|--------|
| `get_primary()` | `subset()` 筛选行 | **保留**所有列 |
| `get_plant()` | `expand_rows()` 扩展行 | **保留**所有列 |
| `get_line()` | `subset()` 筛选行 | **保留**所有列 |
| `get_population()` | 创建新数据框，只复制特定列 | **丢失**88列 |

只有 `get_population()` 会丢列。解决：在 `get_population()` 之前保存 trait 列，
之后用 `source` 作为键 merge 回来。

```r
trait_cols <- c("XiaoQuShiShouMianJi", "XiaoQuChanLiang", ...)   # 88 列
trait_cols_exist <- trait_cols[trait_cols %in% names(mydata)]
if (length(trait_cols_exist) > 0) {
  origin_for_trait <- mydata[, c("name", trait_cols_exist), drop = FALSE]
  names(origin_for_trait)[1] <- "source"
} else {
  origin_for_trait <- NULL
}
mydata <- soyplant::get_population(mydata)
# ... planting() ...
if (!is.null(origin_for_trait) && "source" %in% names(planted_loc)) {
  planted_loc <- merge(planted_loc, origin_for_trait, by = "source", all.x = TRUE, sort = FALSE)
}
```

---

## 分析与报告子系统

### 5. 手算亩产必然对不上

**现象：** 自己用 SQL / Python 算出的亩产与报告、应用界面、导出表不一致
**原因：** 1.5×IQR 对照剔除、两套增产基准、位次阈值、倒伏排除只在管线里有实现
**解决：** 一律走 `scripts/analyze_trial.R` 或 `analysis_run()`

### 6. 查对照数查出 0 行

**现象：** `where is_ck = 1` 查出 0 行，误判成「这个试验没有对照」
**原因：** `is_ck` 列存的是字符串 `'1.0'` / `'0.0'`
**解决：** `where cast(is_ck as real) = 1`

### 7. 没有对照小区时晋级通道整体失效

**现象：** 管线不生成 `promoted.csv`；全部行进 `eliminated.csv`；增产率/位次全 NA；
`increase_stats.csv` 里出现 `NA` / `-Inf` / `Inf`
**解决：** §晋级 写成「不适用 + 原因」而不是省略；**管线脏值绝对不能进报告正文**

### 8. 图表分母不是有效数

**现象：** 产量等级分布 / 增产分布图的分母是全部小区数（如 400），不是有效数
**原因：** `case_when(..., TRUE ~ "兜底档")` 把 NA 行吞进最后一档
**解决：** 图注必须交代分母，并补一个剔除空值后的干净口径数字

### 9. 空白图被引用进报告

**现象：** 株高/百粒重整列为空时，相关性矩阵、株高vs产量、百粒重vs产量渲染成空白 PNG
**解决：** `rpt_triage_plots()` 自动分诊剔除；自检器的「未引用空白图」项兜底

### 10. 亲本晋级口径退化

**现象：** 材料数 < 60 时所有材料的亲本晋级率都是 1.000，散点塌成一条竖线
**原因：** `analyze_parent_cross()` 把亲本晋级写死为「较平均对照位次 ≤ 60」
**解决：** 判据 `parent_rank_degenerate` 会自动触发；「亲本晋级表现」图剔除并写明原因

### 11. 两张晋级表份数不一致

**现象：** 表 7-5（筛选口径）与表 7-7/7-8（亲本口径）份数对不上
**原因：** 亲本口径不跟 `--rank` 走，写死 60
**解决：** 判据 `parent_threshold_mismatch` 触发；§7.5 加 ⚠️ 说明

### 12. 叙述侧车数字与管线不符

**现象：** 生成器报「叙述侧车数字与管线不符：N 处」
**解决：** 规则 `narrative_number_mismatch`（blocker）会打印具体段落与数字；
改叙述，不要改管线

### 13. 多点体裁的 Excel 与报告打架

**现象：** 报告说晋级 4 份，Excel 晋级清单列 470 份
**原因：** 管线在 `analysis_run()` 里先按**单点**位次口径写了一份 Excel，
多点覆盖之后不重写
**解决：** 生成器在覆盖后重出一次 Excel —— **别信管线写的那份**

### 14. 表/图编号指错表

**现象：** 自检器报「编号前缀 ≠ 所在小节号」
**原因：** 编号前缀随小节走（§七 → `7`），写成 `4-1` 就指错表
**解决：** 前缀取小节号；真源是模板 yml 的 `section:` 字段

---

## 开发注意事项

### 1. 数据过滤顺序

1. 世代筛选（min_f, max_f）
2. new_rows > 0 筛选
3. get_population() 筛选（next_stage == "群体"）
4. planting() 添加对照行

### 2. 列名规范

- 统一使用 `new_rows`（复数），不要用 `new_row`
- `is_ck` 使用整数 0/1，不要用浮点数

### 3. merge 操作规范

如果需要 merge 且结果中包含被覆盖的列，必须在 merge 前保存，merge 后恢复。

### 4. 口径住代码，措辞住文档

改口径时：
1. 改 `shared/analysis/report_rules.R`（唯一真相源）
2. 跑 `Rscript scripts/export_report_rules_md.R` 同步规则表文档
3. 跑 `Rscript scripts/export_report_rules_md.R --check` 确认无漂移

> 规则条数与内容以 `references/口径规则表.md` 为准。文档复述规则表就会两边漂移
> ——本项目已经吃过一次亏，一批 `docs(skill): 补坑` 全是漂移的代价。

### 5. `data/` 目录绝对不要写

该目录曾被同步工具搬过，留下过 `field_book.sync-conflict-*.sqlite-shm` 冲突残留。
活着的 SQLite 库 + 多机同步 = 库损坏的经典方式。**只读、只读、只读。**

主库是 WAL 模式，只读打开有讲究：
- `mode=ro` 只在 `-shm` 旁路文件**已存在**时能打开
- `immutable=1` 能打开，但它让 SQLite **假装这不是 WAL**，**完全看不见 `-wal`**
  —— 有未 checkpoint 的写入时会**静默读到旧数据**

---

## 依赖包

```r
install.packages(c(
  "shiny", "shinyjs", "bslib", "dplyr", "openxlsx", "DT",
  "ggplot2", "DBI", "RSQLite", "corrplot", "fmsb", "ggrepel",
  "RColorBrewer", "scales", "htmltools", "yaml", "jsonlite"
))
devtools::install_github("zhaoqingsonga/soyplant")
```

`report_check.R` 只依赖 base R，可脱离 Shiny 应用独立运行。
