# 田间记录本生成及数据分析系统 (book_plot)

基于 `soyplant` 库的大豆育种试验 Web 应用。一站式完成**田间试验数据管理 → 记录本生成 → 统计分析 → 试验报告自动装配**。

## 功能模块

| 模块 | 说明 |
|------|------|
| 群体记录本 | 处理 F1-F7 群体数据，生成群体种植记录本 |
| 单株记录本 | 从群体数据中选择单株，生成单株记录本 |
| 株行记录本 | 从单株数据升级株行，生成株行记录本 |
| 产比记录本 | 处理杂交组合数据，生成初级产比及以上种植记录本 |
| 试验管理 | 集中管理所有试验数据，支持上传、维护、查看；点选试验后「分析」按钮出现，一键跑完整分析管线 |
| E智导入 | 导入 E 智平台采集的质量性状数据 |
| 其它试验 | 导入外部（区域试验）数据并单独分析 |

> 田间种植设计模块曾于 2026-04 拆为独立软件「田间试验种植规划系统」，**已于 2026-11-29 合并回来**：
> 代码在 `shared/designplot/`，由 `app.R` 加载，界面入口是「田间种植」（田间规划 / 种植试验 / 种植展示 / 播种列表 / 田间布局图）。
> 独立仓库 `~/GitHub/designplot2026` 已停更，不是正源。

## 数据流程

```
上传数据 → 试验管理 → 选择记录本类型 → 生成记录本 → 导出 Excel
                              ↓
                        分析管线 run_analysis()
                              ↓
              图表 + 数据表 + Markdown/HTML/Excel
                              ↓
                    试验报告生成器 build_trial_report.R
                              ↓
                    试验报告.md → Obsidian vault
```

**核心纪律**：产量数字一律来自分析管线，禁止手算。亩产、增产率、位次、晋级名单
必须由 `run_analysis()` 产出 —— 对照离群剔除（1.5×IQR）、两套增产基准、位次阈值、
倒伏排除这四件事只在管线里有统一实现，手算结果与应用界面、导出表全都对不上。

## 目录结构

```
book_plot/
├── app.R                       # 主程序入口（Shiny）
├── run.sh                      # 启动脚本
├── migrate_designplot_schema.R # 数据库迁移脚本
├── shared/                     # 共享模块
│   ├── helpers.R               # 辅助函数
│   ├── db_persistence.R        # SQLite 数据持久化
│   ├── field_constants.R       # 字段常量
│   ├── mod_experiments.R       # 试验管理模块
│   ├── mod_line_selection.R    # 株行记录本模块
│   ├── mod_plant.R             # 单株记录本模块
│   ├── mod_population.R        # 群体记录本模块
│   ├── mod_yield_test.R        # 产比记录本模块
│   ├── mod_analysis.R          # 分析模块（Shiny 入口）
│   ├── mod_settings.R          # E智导入模块
│   ├── mod_regional_import.R   # 其它试验导入模块
│   ├── mod_other_analysis.R    # 其它试验分析模块
│   ├── import_traits.R         # E智性状导入
│   ├── import_regional.R       # 区域试验导入
│   ├── db_other_trials.R       # 其它试验库持久化
│   ├── other_trials_loader.R   # 外部试验 → 主管线列结构翻译层
│   ├── analysis/               # 分析管线 + 报告生成器
│   │   ├── analysis_module.R   # analysis_run() 统一入口
│   │   ├── analysis_yield_core.R # 产量统计 + 核心图
│   │   ├── analysis_screening.R # 品种筛选（晋级/分离/淘汰）
│   │   ├── analysis_parent_cross.R # 优异组合与亲本筛选
│   │   ├── analysis_quality_traits.R # 质量性状分布
│   │   ├── analysis_radar.R / analysis_gge.R # 雷达图 / GGE 分析
│   │   ├── analysis_column_map.R # 列名映射
│   │   ├── analysis_export.R   # Excel 导出
│   │   ├── analysis_yield_growth_chart.R # 生育期 vs 产量
│   │   ├── multi_site_screening.R # 多点鉴定筛选口径
│   │   ├── report_rules.R      # 口径规则表（单一真相源）
│   │   ├── report_preflight.R  # 口径判定引擎
│   │   ├── report_stats.R      # 叙述数字校验（rpt_check_narrative_numbers）
│   │   ├── report_blocks.R     # 表/图块渲染 + 事实卡派生（rpt_derive_facts）
│   │   ├── report_assemble.R   # 报告装配
│   │   ├── report_check.R      # 交付自检器（约 74 项）
│   │   ├── report_field_notes.R # 田间评价合并
│   │   ├── report_templates/   # 编排模板（primary.yml / multi_site.yml）
│   │   │   └── sections/       # 逐节 Markdown 模板
│   │   └── analysis_html_report.R # HTML 报告
│   └── designplot/             # 田间种植图模块（app.R 已加载，2026-11-29 恢复）
├── scripts/                    # 命令行入口
│   ├── analyze_trial.R         # 分析管线 CLI
│   ├── build_trial_report.R    # 试验报告生成器 CLI
│   ├── check_trial_report.R    # 报告交付自检器
│   ├── export_report_rules_md.R # 口径规则表导出 / 漂移检查
│   ├── fix_f1_parent_names.sql / rollback_f1_parent_names.sql
├── 报告配置/trials/            # 试验级配置（trial_no / 体裁 / 设计参数）
├── .dsh/skills/                # 项目 Skill
│   ├── book-plot/SKILL.md      # 库结构与查询纪律
│   └── trial-report-writer/    # 报告撰写铁律与口径规则
├── data/                       # SQLite 数据库存储目录（只读）
├── 分析输出/                    # 管线与报告产物（gitignored）
├── www/                        # 静态资源
└── test_output/                # 回归验证产物
```

## 安装依赖

```r
install.packages(c(
  "shiny", "shinyjs", "bslib", "dplyr", "openxlsx", "DT",
  "ggplot2", "DBI", "RSQLite", "corrplot", "fmsb", "ggrepel",
  "RColorBrewer", "scales", "htmltools", "yaml", "jsonlite"
))
devtools::install_github("zhaoqingsonga/soyplant")
```

## 运行方式

### 本地运行

```r
shiny::runApp()
# 或使用启动脚本
./run.sh
```

### 服务器部署

pm2 配置统一放在 `~/GitHub/.pm2-config/ecosystem.config.js`，与 soy_cross_v2 一并管理：

```bash
pm2 start ~/GitHub/.pm2-config/ecosystem.config.js
pm2 logs book-plot
```

默认端口 3681，可用 `PORT` 环境变量覆盖。

## 命令行入口

三个脚本都是**只读**的（只读库、只写输出目录），且与应用内「分析」标签页同源同口径。

```bash
# 1) 分析管线
Rscript scripts/analyze_trial.R --list                                  # 列出可分析试验
Rscript scripts/analyze_trial.R --exp <试验ID> --out "分析输出/<试验编号>" # 全套产物
Rscript scripts/analyze_trial.R --exp <试验ID> --json --json-out /tmp/x.json  # 结构化结论
Rscript scripts/analyze_trial.R --exp <试验ID> --place 安徽宿州          # 多点试验按单点分析

# 2) 试验报告生成器
Rscript scripts/build_trial_report.R --list                    # 查可用试验配置
Rscript scripts/build_trial_report.R --trial N-4.2 --rank 100   # 生成报告
Rscript scripts/build_trial_report.R --trial N-4.2 --preflight-only    # 只出事实卡
Rscript scripts/build_trial_report.R --trial N-4.2 --to-vault --force   # 发布到 Obsidian vault

# 3) 交付自检器（约 74 项）
Rscript scripts/check_trial_report.R "<报告.md>" [--json] [--strict]

# 4) 口径规则表漂移检查
Rscript scripts/export_report_rules_md.R --check
```

常用参数：`--rank` 晋级位次阈值、`--plant` 分离选单株阈值、`--lodging 9,7` 排除倒伏等级。

## 报告生成器架构

报告按「**机器写事实，人写叙述**」分工：

| 层 | 职责 | 位置 |
|---|---|---|
| 规则 | 口径判据的**单一真相源** | `shared/analysis/report_rules.R` |
| 判定 | 逐条判定并分三级（blocker/warn/info）落位 | `shared/analysis/report_preflight.R` |
| 装配 | 表/图块 → 叙述 → 交叉引用 → 事实，插值成文 | `shared/analysis/report_assemble.R` |
| 叙述 | **唯一人工输入**，按 `## <名称>` 段落填 | `分析输出/<试验ID>_yield_test/报告/叙述.md` |
| 编排 | 表/图编号与顺序的唯一真相源 | `shared/analysis/report_templates/{primary,multi_site}.yml` |

生成器只读 `叙述.md`、只创建不覆盖；缺省的段落保留 `<<名称>>` 留白。
田间管理措施、试验地选择、群体观察要点、照片、育种判断句仍需人工填写。

**两种体裁**：`primary`（单点初级产比）与 `multi_site`（多点鉴定）。两者晋级口径不同
（单点＝两套对照位次同时 ≤ 阈值；多点＝每点前 25% 且 ≥70% 的点入围），
单点节模板不可复用给多点。

## 数据库

主库 `data/field_book.sqlite`（WAL 模式）核心表：

| 表 | 说明 |
|---|---|
| `population_field_records` | 群体田试记录（含 88 个性状字段） |
| `plant_field_records` | 单株田试记录 |
| `line_selection_field_records` | 株行田试记录 |
| `yield_test_field_records` | 产比田试记录 |
| `experiments` / `*_records` | 试验基本信息与上传原始数据 |

另有 `data/other_trials.sqlite`（外部导入试验，列结构不同，由
`shared/other_trials_loader.R` 翻译成主管线兼容结构）。

> ⚠️ **`data/` 目录绝对不要写。** 该目录曾被同步工具搬过，留下过
> `field_book.sync-conflict-*.sqlite-shm` 冲突残留；活着的 SQLite 库 + 多机同步
> 是库损坏的经典方式。

## 输出产物

**分析管线**（`分析输出/<试验ID>_<类型>/`）：

- `图表/` —— 亩产分布、产量等级分布、增产分布、生育期分布、生育期vs产量、
  性状分布×5、筛选前后性状对比、雷达图、亲本晋级表现、相关性矩阵、株高/百粒重vs产量
- `数据表/` —— `yield_ranking` / `promoted` / `eliminated` / `cross_stats` /
  `parent_stats` / `overview` / `yield_stats` / `growth_stats` / `increase_stats`
- `分析报告.md` / `.html` / `.xlsx` / `.zip`

**报告生成器**（`分析输出/<试验ID>_<类型>/报告/`）：

- `试验报告.md` —— 最终报告
- `叙述.md` —— 人工输入侧车
- `事实卡.md` —— 口径事实与规则触发情况
- `slots.json` / `manifest.yml` —— 块注册表与装配清单
- `试验报告_images/` —— 正文引用的图（孤儿 PNG 自动清理）

## 开发

详见 [DEVELOPMENT.md](./DEVELOPMENT.md)

## 依赖

- R >= 4.0
- Shiny / bslib / shinyjs / DT
- dplyr / ggplot2 / openxlsx
- soyplant (GitHub: zhaoqingsonga/soyplant)
- DBI / RSQLite
- corrplot / fmsb / ggrepel / RColorBrewer / scales
- yaml / jsonlite / htmltools
