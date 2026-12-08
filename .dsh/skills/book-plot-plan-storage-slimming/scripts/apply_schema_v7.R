#!/usr/bin/env Rscript
# book_plot schema v7 迁移执行脚本（阶段 1）
#
# 用途：在真实库上执行 initDesignplotDb() 的 v7 段（plan_runs 加 11 列 + 建 plan_materials），
#       并核对数据零损失。不启动 Shiny。
#
# 用法：
#   cd ~/GitHub/book_plot
#   cp -p data/field_book.sqlite data/field_book.sqlite.bak-v7-$(date +%Y%m%d-%H%M%S)
#   Rscript ~/.hermes/profiles/bee/skills/book-plot-field-book/book-plot-plan-storage-slimming/scripts/apply_schema_v7.R
#
# 前提：迁移代码已经写进 shared/designplot/sqlite_persistence.R 的
#       if (current_ver < 7L) 段，且 SCHEMA_VERSION <- 7L。

suppressMessages({ library(DBI); library(RSQLite) })

PROJ <- "/Users/m4/GitHub/book_plot"
src  <- file.path(PROJ, "shared/designplot/sqlite_persistence.R")
db   <- file.path(PROJ, "data/field_book.sqlite")

if (!file.exists(src)) stop("找不到 ", src)
if (!file.exists(db))  stop("找不到 ", db)

suppressMessages(source(src))

# ---- 迁移前快照 ----
con <- connectDesignplotDb(db)
on.exit(try(DBI::dbDisconnect(con), silent = TRUE), add = TRUE)

bump <- function(con) {
  con2 <- connectDesignplotDb(db)
  on.exit(DBI::dbDisconnect(con2), add = TRUE)
  getSchemaVersion(con2)
}
cat("迁移前 schema_version:", bump(con), "\n")

counts_before <- list(
  plan_runs            = DBI::dbGetQuery(con, "SELECT count(*) n FROM plan_runs")$n,
  plan_slots           = DBI::dbGetQuery(con, "SELECT count(*) n FROM plan_slots")$n,
  plant_assignments    = DBI::dbGetQuery(con, "SELECT count(*) n FROM plant_assignments")$n,
  experiment_plant_runs= DBI::dbGetQuery(con, "SELECT count(*) n FROM experiment_plant_runs")$n
)

# ---- 执行迁移 ----
cat("执行 initDesignplotDb() ...\n")
initDesignplotDb(con)
cat("迁移后 schema_version:", bump(con), "\n\n")

# ---- 列清单 ----
cat("=== plan_runs 列 ===\n")
info <- DBI::dbGetQuery(con, "PRAGMA table_info(plan_runs)")
for (i in seq_len(nrow(info))) cat(sprintf("  %-20s %s\n", info$name[i], info$type[i]))

cat("\n=== plan_materials 表 ===\n")
mt <- tryCatch(DBI::dbGetQuery(con, "PRAGMA table_info(plan_materials)"),
               error = function(e) NULL)
if (is.null(mt) || nrow(mt) == 0) {
  cat("  ✗ 表没建出来\n")
} else {
  for (i in seq_len(nrow(mt))) cat(sprintf("  %-20s %s\n", mt$name[i], mt$type[i]))
}

# ---- 数据零损失核对 ----
cat("\n=== 数据核对 ===\n")
ok <- TRUE
for (nm in names(counts_before)) {
  now <- DBI::dbGetQuery(con, sprintf("SELECT count(*) n FROM %s", nm))$n
  flag <- if (identical(as.integer(now), as.integer(counts_before[[nm]]))) "✓" else { ok <<- FALSE; "✗" }
  cat(sprintf("  %s %-22s %d -> %d\n", flag, nm, counts_before[[nm]], now))
}

ic <- DBI::dbGetQuery(con, "PRAGMA integrity_check")[1, 1]
cat("  integrity_check:", ic, if (identical(ic, "ok")) "✓" else "✗", "\n")

# ---- design_from_left 实际值分布（别假设它恒为 0）----
cat("\n=== design_from_left 值分布（务必实测，别假设）===\n")
d <- DBI::dbGetQuery(con, "SELECT design_from_left v, count(*) n FROM plan_runs GROUP BY 1")
for (i in seq_len(nrow(d))) cat(sprintf("  value=%-6s %d 行\n", d$v[i], d$n[i]))

cat("\n", if (ok) "完成，数据无损失。" else "⚠️ 有行数变化，回滚！", "\n")
