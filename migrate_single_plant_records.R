# =============================================================================
# migrate_single_plant_records.R
# 一次性脚本：把「单株考种/测序单株考种」记录本从株行表搬到单株表
#
# 背景：
#   早期无「单株」菜单，单株工作录在株行模块（旧版 get_plant()+get_line()）。
#   现新增单株模块（plant_records / plant_field_records），本脚本把历史单株记录迁过去。
#
# 迁移内容：
#   line_selection_records        -> plant_records        (9 本，name LIKE '%单株考种%')
#   line_selection_field_records   -> plant_field_records  (对应田间记录)
#   保留原 experiment_id / experiment_name / has_generated / raw_data 等全部列。
#
# 用法：
#   Rscript migrate_single_plant_records.R             # 预演（不写入）
#   Rscript migrate_single_plant_records.R --apply     # 正式执行（先自动备份）
#
# 还原：用备份文件 cp 覆盖 data/field_book.sqlite
# =============================================================================

library(RSQLite)

args <- commandArgs(trailingOnly = TRUE)
dry_run <- !("--apply" %in% args)

db_path <- file.path("data", "field_book.sqlite")
if (!file.exists(db_path)) stop("数据库不存在: ", db_path)

con <- dbConnect(SQLite(), dbname = db_path)
on.exit(dbDisconnect(con), add = TRUE)
dbExecute(con, "PRAGMA journal_mode = WAL")
dbExecute(con, "PRAGMA busy_timeout = 5000")

# ---- 1. 找出待迁移记录 ----
recs <- dbGetQuery(con,
  "SELECT experiment_id, experiment_name FROM line_selection_records WHERE experiment_name LIKE '%单株考种%' ORDER BY created_at")

cat(sprintf("=== 待迁移记录本: %d 本 ===\n", nrow(recs)))
if (nrow(recs) > 0) print(recs$experiment_name)

if (nrow(recs) == 0) {
  cat("无匹配记录，退出。\n")
  quit(save = "no")
}

ids <- recs$experiment_id
id_in <- paste(sprintf("'%s'", ids), collapse = ",")
n_field <- dbGetQuery(con, sprintf(
  "SELECT COUNT(*) n FROM line_selection_field_records WHERE experiment_id IN (%s)", id_in))$n
cat(sprintf("待迁移田间记录: %d 行\n", n_field))

if (dry_run) {
  cat("=== DRY RUN 完成（未写入）。确认后加 --apply 执行。 ===\n")
  quit(save = "no")
}

# ---- 2. 备份 ----
bak <- paste0(db_path, ".bak-", format(Sys.time(), "%Y%m%d-%H%M%S"))
file.copy(db_path, bak, overwrite = FALSE)
cat("已备份:", bak, "\n")

# ---- 3. 事务内迁移 ----
dbBegin(con)
tryCatch({
  # 记录本（显式 9 列，不含 record_id，目标表自增）
  dbExecute(con,
    "INSERT INTO plant_records (experiment_id, source_id, experiment_name, total_rows, has_generated, raw_data, generated_at, created_at, updated_at)
     SELECT experiment_id, source_id, experiment_name, total_rows, has_generated, raw_data, generated_at, created_at, updated_at
     FROM line_selection_records WHERE experiment_name LIKE '%单株考种%'")

  # 田间记录（动态列名，去掉 record_id）
  cols <- dbGetQuery(con, "PRAGMA table_info(line_selection_field_records)")$name
  cols <- setdiff(cols, "record_id")
  col_sql <- paste(cols, collapse = ", ")
  dbExecute(con, sprintf(
    "INSERT INTO plant_field_records (%s) SELECT %s FROM line_selection_field_records WHERE experiment_id IN (%s)",
    col_sql, col_sql, id_in))

  # 删源（先田间后记录本）
  dbExecute(con, sprintf("DELETE FROM line_selection_field_records WHERE experiment_id IN (%s)", id_in))
  dbExecute(con, "DELETE FROM line_selection_records WHERE experiment_name LIKE '%单株考种%'")

  dbCommit(con)
  cat("=== 迁移完成 ===\n")
}, error = function(e) {
  dbRollback(con)
  stop("迁移失败，已回滚: ", conditionMessage(e))
})

# ---- 4. 校验 ----
cat("\n=== 迁移后计数 ===\n")
cat("plant_records:            ", dbGetQuery(con, "SELECT COUNT(*) n FROM plant_records")$n, "\n")
cat("plant_field_records:      ", dbGetQuery(con, "SELECT COUNT(*) n FROM plant_field_records")$n, "\n")
cat("line_selection_records:   ", dbGetQuery(con, "SELECT COUNT(*) n FROM line_selection_records")$n, "\n")
cat("line_selection_field_records: ", dbGetQuery(con, "SELECT COUNT(*) n FROM line_selection_field_records")$n, "\n")

# 关联完整性：9 个 experiment_id 是否都在 plant_field_records 中
missing <- dbGetQuery(con, sprintf(
  "SELECT COUNT(*) n FROM plant_records r WHERE NOT EXISTS (SELECT 1 FROM plant_field_records f WHERE f.experiment_id = r.experiment_id)"))$n
cat("无田间记录关联的记录本数: ", missing, "（应为 0）\n")
