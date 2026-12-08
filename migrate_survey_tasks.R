#!/usr/bin/env Rscript
# =============================================================================
# migrate_survey_tasks.R
# 为存量库补建「田间调查任务」三张表（幂等，可重复执行）
#
# 用法：
#   Rscript migrate_survey_tasks.R                # 用 data/field_book.sqlite
#   Rscript migrate_survey_tasks.R --db 副本.sqlite
#
# 说明：
#   - 应用启动时 initDb() 也会自动建表，本脚本是给"不开应用、只想补表"时用的
#   - 只建表，不动任何既有表结构和既有数据
# =============================================================================

.args_all <- commandArgs(trailingOnly = FALSE)
.file_arg <- grep("^--file=", .args_all, value = TRUE)
.script_path <- if (length(.file_arg)) sub("^--file=", "", .file_arg[1]) else ""
.project_root <- normalizePath(file.path(dirname(.script_path), ".."), mustWork = FALSE)
if (file.exists(file.path(.project_root, "app.R"))) setwd(.project_root)

suppressPackageStartupMessages({
  library(DBI); library(RSQLite)
})

source("shared/db_persistence.R")
source("shared/survey_tasks.R")

args <- commandArgs(trailingOnly = TRUE)
db_path <- defaultDbPath()
if ("--db" %in% args) {
  i <- which(args == "--db")[1]
  if (i < length(args)) db_path <- args[i + 1]
}

if (!file.exists(db_path)) {
  cat("数据库不存在：", db_path, "\n", sep = "")
  quit(status = 1)
}

cat("目标库：", normalizePath(db_path), "\n", sep = "")

con <- connectDb(db_path)
on.exit(DBI::dbDisconnect(con), add = TRUE)

initDb(con)
ensureSurveyTables(con)

cat("\n=== 田间调查任务表 ===\n")
for (tbl in c("survey_tasks", "survey_task_items", "survey_task_values")) {
  n <- DBI::dbGetQuery(con, sprintf("SELECT COUNT(*) n FROM %s", tbl))$n[1]
  cols <- DBI::dbGetQuery(con, sprintf("PRAGMA table_info(%s)", tbl))$name
  cat(sprintf("  %-20s %5d 行   列：%s\n", tbl, n, paste(cols, collapse = ", ")))
}

cat("\n完成。\n")
