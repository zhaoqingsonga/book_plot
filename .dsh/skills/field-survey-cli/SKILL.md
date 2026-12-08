---
name: field-survey-cli
description: book_plot 田间调查任务（田间备注）的命令行入口。选试验/编号/性状→建任务→记值→预览→回写记录本，并支持打星（整体评价=好）与结构化评价维度（熟期/粒大小/抗性/…）。当需要在田间快速记录"哪些材料表现好""某材料疑似根腐病"这类观察，或要查好材料名单时使用。写操作只改 survey_* 四张表与记录本的田间备注列。
whenToUse: 用户说"记一下""表现好""不抗除草剂""疑似根腐病""好材料名单""田间调查""调查任务"，或要把豆包/微信里的田间口述记录落到 book_plot 数据库时。
---

# 田间调查任务 CLI（book_plot）

**一句话**：用「哪个试验 + 哪些编号 + 哪些性状」把要调查的东西预置进数据库，田里填完手动回写记录本。

```bash
cd /Users/m4/GitHub/book_plot
Rscript scripts/survey_task.R <子命令> [参数]
```

所有子命令都支持 `--db <sqlite路径>`（默认 `data/field_book.sqlite`）。

---

## 0. 最短路径（田间最常用的三步）

```bash
# ① 找试验
Rscript scripts/survey_task.R --list-exps --place 三亚

# ② 看这个试验有哪些编号
Rscript scripts/survey_task.R --list-plots --exp <试验ID>

# ③ 建一轮调查任务（预置"要查哪些编号"）
Rscript scripts/survey_task.R --new --exp <试验ID> --codes 1-16 --date 2026-12-08 --stage 苗期
```

## 1. 全部子命令

| 命令 | 作用 | 主要参数 |
|---|---|---|
| `--list-exps` | 列出试验（编号数 + 地点） | `--place 三亚`、`--type yield_test\|population\|line_selection` |
| `--list-plots` | 某试验的编号清单 | `--exp`（多点试验加 `--place`） |
| `--new` | **建一轮调查任务** | `--exp`、`--codes 1-16,20`（支持区间）或 `--all`、`--date YYYY-MM-DD`、`--stage`、`--note` |
| `--add-note` | 给本轮编号写备注 | `--task`、`--code N --text "..."` 或 `--file 备注.csv`；可加 `--flag good`、`--tag 熟期=早`（可重复） |
| `--show` | 看某任务的编号与已记内容 | `--task` |
| `--list-tasks` | 任务列表（含进度 n/m、状态） | `--exp`、`--status open\|closed\|all` |
| `--list-good` | **好材料榜**（判为"整体评价=好"的材料） | `--exp` |
| `--export` | 导出本轮填写模板 | `--task`、`--out 田间表.csv\|.xlsx` |
| `--import` | 导回填好的文件 | `--task`、`--file` |
| `--preview-writeback` | **回写预览**（只看 diff，不改库） | `--exp`（可加 `--task` 限定某轮） |
| `--writeback` | **回写记录本**（只 UPDATE） | `--exp`、`--yes` |
| `--close-task` | 本轮收工（定稿） | `--task` |
| `--reopen-task` | 收工后又要改 | `--task` |
| `--delete-task` | 删任务（含条目/值/维度） | `--task`、`--yes`；已收工的任务还要 `--force` |

## 2. 记一条观察（完整流程）

```bash
# 建任务
T=$(Rscript scripts/survey_task.R --new --exp YIELD_20261123101712_5872 \
      --codes 1-3 --date 2026-12-08 --stage 苗期 | grep -o 'SFT_[0-9a-z_]*' | head -1)

# 记值 + 打星（"整体评价=好"）
Rscript scripts/survey_task.R --add-note --task $T --code 1 \
      --text "长势表现较好" --flag good

# 一次说多件事 → 拆成多个维度
Rscript scripts/survey_task.R --add-note --task $T --code 2 \
      --text "熟得比较早、粒比较大、抗病性比较好" \
      --tag 熟期=早 --tag 粒大小=大粒 --tag 抗性=抗病好

# 预览（先看，不改库）
Rscript scripts/survey_task.R --preview-writeback --exp YIELD_20261123101712_5872

# 回写记录本
Rscript scripts/survey_task.R --writeback --exp YIELD_20261123101712_5872 --yes
```

## 3. 记完之后的样子

记录本 `TianJianBeiZhu` 列（写回后）：

```
12-08｜长势表现较好 ⭐
12-08｜熟得比较早、粒比较大、抗病性比较好
```

- **格式 `MM-DD｜正文`**：试验报告附录 A「田间评价时间线」只认这个格式，
  旧格式 `[2026-12-08] 正文` 会被解析成一条无日期的普通备注（**静默降级**）
- **多轮用 `；` 连接**，按日期升序；每轮开头是 `MM-DD｜`
- **⭐** 只加在判为"整体评价=好"的那一轮末尾（与生产库手写备注风格一致）
- 结构化表 `survey_task_values.survey_date` 存**完整日期** `YYYY-MM-DD`，
  文本列才用 `MM-DD`

## 4. 数据落在哪

| 表 | 内容 | 关键字段 |
|---|---|---|
| `survey_tasks` | 任务头：一轮调查 | `task_id` / `experiment_id` / `stage` / `survey_date` / `status`(`open`\|`closed`) |
| `survey_task_items` | 本轮调查了哪些编号 | `task_id` / `fieldid` / `code` / `status`(`pending`\|`filled`\|`skipped`) |
| `survey_task_values` | 每轮每编号的**原话** | `task_id` / `fieldid` / `trait_name` / `value_text` / `survey_date` / `prev_text` |
| `survey_task_tags` | **结构化维度**（原话的派生） | `task_id` / `fieldid` / `dim` / `dim_value` |

**两层结构**：原话层（`value_text`，一个字不丢）+ 维度层（`survey_task_tags`，可查询）。
★ 就是 `dim='整体评价' AND dim_value='好'`。

维度字典（`SURVEY_DIM_DICT`，可自定义新维度不用改表）：
整体评价 / 熟期 / 粒大小 / 抗性 / 叶大小 / 株高 / 底荚高 / 株型 / 倒伏

## 5. 回查（SQL 直接查）

```sql
-- 所有判为好的（★）
SELECT i.name, v.value_text
  FROM survey_task_tags g
  JOIN survey_task_items i ON i.task_id=g.task_id AND i.fieldid=g.fieldid
  LEFT JOIN survey_task_values v
         ON v.task_id=g.task_id AND v.fieldid=g.fieldid AND v.trait_name='TianJianBeiZhu'
 WHERE g.dim='整体评价' AND g.dim_value='好';

-- 组合：早熟 且 抗性好
WHERE (dim='熟期' AND dim_value='早') AND (dim='抗性' AND dim_value LIKE '%好%')
```

命令行等价：`--list-good [--exp <试验ID>]`。

## 6. 硬规矩（违反会出事）

1. **绝不往 `*_field_records` 插行。** 分析管线 `analysis_load_trial()` 读该试验的
   **全部行且不去重**，插一行同一编号就会**亩产双计数**。回写**只 UPDATE**
   （定位键 `fieldid + experiment_id` 双条件）。
2. **回写是手动 + 预览。** 先 `--preview-writeback` 看 diff，再 `--writeback --yes`。
3. **合并规则是精确匹配**：旧行被替换 ⟺ 日期 ∈ 我们记录过的日期 **且** 正文 ∈
   我们写过的正文。**不能只按日期删**——生产库手写备注也是 `MM-DD｜` 格式，
   按日期删会抹掉用户手写的内容。
4. **产量口径一律走 `run_analysis()`**，本功能只写文本备注，不产出任何产量结论。
5. **`data/` 目录不要手工改**，走 CLI/应用写库。SQLite 库 + 两台机器同步 = 库损坏。

## 7. 常见报错

| 现象 | 原因 / 处理 |
|---|---|
| `编号不在该试验里：99` | 编号超范围，用 `--list-plots` 核对 |
| `编号在试验内不唯一（多重复）` | 多点试验同一编号在多个地点各一条 → 加 `--place <地点>` 收窄范围 |
| `任务 X 已收工，不能再改` | 先 `--reopen-task`，或加 `--force` |
| `已收工的任务删除要显式加 --force` | 加 `--force` |

## 8. 相关

- 持久层源码：`shared/survey_tasks.R`
- 建表脚本：`Rscript migrate_survey_tasks.R`（幂等）
- 单测：`Rscript -e "testthat::test_dir('tests')"`
- 方案文档：`.planning/phases/02-field-survey-tasks/03-PLAN.md`（CLI）、
  `.planning/phases/03-field-survey-ui/03-PLAN.md`（UI）
