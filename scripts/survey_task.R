#!/usr/bin/env Rscript
# ==============================================================================
# 田间调查任务 —— 命令行入口
#
# 用法：
#   Rscript scripts/survey_task.R --list-exps [--place 三亚] [--type yield_test]
#   Rscript scripts/survey_task.R --list-plots --exp <试验ID>
#   Rscript scripts/survey_task.R --new --exp <试验ID> --codes 1-16,20 --date 2026-12-08 [--stage 花期]
#   Rscript scripts/survey_task.R --new --exp <试验ID> --all --date 2026-12-08
#   Rscript scripts/survey_task.R --add-note --task <任务ID> --code 3 --text "花期整齐"
#   Rscript scripts/survey_task.R --add-note --task <任务ID> --file filled.csv
#   Rscript scripts/survey_task.R --list-tasks [--exp <试验ID>]
#   Rscript scripts/survey_task.R --show --task <任务ID>
#   Rscript scripts/survey_task.R --export --task <任务ID> --out notes.xlsx
#   Rscript scripts/survey_task.R --import --task <任务ID> --file filled.csv
#   Rscript scripts/survey_task.R --preview-writeback --exp <试验ID>
#   Rscript scripts/survey_task.R --writeback --exp <试验ID> [--yes]
#   Rscript scripts/survey_task.R --delete-task --task <任务ID> [--yes]
#
# 通用参数：
#   --db <sqlite路径>   默认 data/field_book.sqlite
#
# 规矩：
#   - 任务值只进 survey_task_values，绝不往记录本表插行（插行会让亩产双计数）
#   - 回写记录本只 UPDATE，且要 --yes 或交互确认
#   - 产量口径一律走 run_analysis()，本脚本不产出任何产量结论
# ==============================================================================

suppressPackageStartupMessages({
  library(DBI); library(RSQLite); library(openxlsx)
})

# 出错时打印调用栈（便于定位）
options(error = function() {
  cat("\n---- 调用栈 ----\n")
  traceback(3)
  quit(status = 1)
})

# ---- 定位项目根目录（本脚本位于 <root>/scripts/）----
.args_all <- commandArgs(trailingOnly = FALSE)
.file_arg <- grep("^--file=", .args_all, value = TRUE)
.script_path <- if (length(.file_arg)) sub("^--file=", "", .file_arg[1]) else ""
.project_root <- normalizePath(file.path(dirname(.script_path), ".."), mustWork = FALSE)
if (file.exists(file.path(.project_root, "app.R"))) setwd(.project_root)

source("shared/db_persistence.R")
source("shared/survey_tasks.R")

usage <- function() {
  cat("田间调查任务（田间备注）\n\n",
      "  Rscript scripts/survey_task.R --list-exps [--place 三亚] [--type yield_test|population|line_selection]\n",
      "  Rscript scripts/survey_task.R --list-plots --exp <试验ID>\n",
      "  Rscript scripts/survey_task.R --new --exp <试验ID> (--codes 1-16,20 | --all)\n",
      "        --date <YYYY-MM-DD> [--stage <期次>] [--note <备注>] [--trait TianJianBeiZhu]\n",
      "  Rscript scripts/survey_task.R --add-note --task <任务ID> --code <编号> --text <备注文本>\n",
      "        [--flag good] [--tag 熟期=早] [--tag 抗性=抗病好]\n",
      "  Rscript scripts/survey_task.R --add-note --task <任务ID> --file <csv|xlsx>\n",
      "  Rscript scripts/survey_task.R --list-tasks [--exp <试验ID>] [--status open|closed|all]\n",
      "  Rscript scripts/survey_task.R --show --task <任务ID>\n",
      "  Rscript scripts/survey_task.R --export --task <任务ID> --out <文件.xlsx|.csv>\n",
      "  Rscript scripts/survey_task.R --import --task <任务ID> --file <文件.csv|.xlsx>\n",
      "  Rscript scripts/survey_task.R --preview-writeback --exp <试验ID> [--task <任务ID>]\n",
      "  Rscript scripts/survey_task.R --writeback --exp <试验ID> [--task <任务ID>] [--yes]\n",
      "  Rscript scripts/survey_task.R --list-good [--exp <试验ID>]\n",
      "  Rscript scripts/survey_task.R --delete-task --task <任务ID> [--yes] [--force]\n",
      "  Rscript scripts/survey_task.R --undo-task --task <任务ID> [--yes] [--force]   # 撤本轮：账本摘行 + 删任务\n",
      "  Rscript scripts/survey_task.R --close-task --task <任务ID>      # 本轮收工（定稿）\n",
      "  Rscript scripts/survey_task.R --reopen-task --task <任务ID>     # 收工后又想改\n\n",
      "  --db <sqlite路径>   默认 data/field_book.sqlite\n",
      "  --force             已收工的任务仍强行写入/删除（默认拦下）\n\n", sep = "")
}

# ---- 参数解析 ----
parse_args <- function(args) {
  opt <- list(cmd = NULL, exp = NULL, task = NULL, codes = NULL, all = FALSE, date = NULL,
              stage = NULL, note = NULL, trait = NULL, code = NULL, text = NULL,
              file = NULL, out = NULL, place = NULL, type = NULL, db = NULL,
              status = NULL, flag = NULL, tag = NULL, yes = FALSE, force = FALSE)
  i <- 1
  while (i <= length(args)) {
    a <- args[i]
    val <- if (i < length(args)) args[i + 1] else NA_character_
    switch(a,
      "--exp"     = { opt$exp     <- val; i <- i + 2 },
      "--task"    = { opt$task    <- val; i <- i + 2 },
      "--codes"   = { opt$codes   <- val; i <- i + 2 },
      "--all"     = { opt$all     <- TRUE; i <- i + 1 },
      "--date"    = { opt$date    <- val; i <- i + 2 },
      "--stage"   = { opt$stage   <- val; i <- i + 2 },
      "--note"    = { opt$note    <- val; i <- i + 2 },
      "--trait"   = { opt$trait   <- val; i <- i + 2 },
      "--code"    = { opt$code    <- val; i <- i + 2 },
      "--text"    = { opt$text    <- val; i <- i + 2 },
      "--file"    = { opt$file    <- val; i <- i + 2 },
      "--out"     = { opt$out     <- val; i <- i + 2 },
      "--place"   = { opt$place   <- val; i <- i + 2 },
      "--type"    = { opt$type    <- val; i <- i + 2 },
      "--db"      = { opt$db      <- val; i <- i + 2 },
      "--status"  = { opt$status  <- val; i <- i + 2 },
      "--flag"    = { opt$flag    <- val; i <- i + 2 },
      "--tag"     = { opt$tag     <- c(opt$tag, val); i <- i + 2 },
      "--yes"     = { opt$yes     <- TRUE; i <- i + 1 },
      "--force"   = { opt$force   <- TRUE; i <- i + 1 },
      "--list-exps"         = { opt$cmd <- "list-exps"; i <- i + 1 },
      "--list-plots"        = { opt$cmd <- "list-plots"; i <- i + 1 },
      "--new"               = { opt$cmd <- "new"; i <- i + 1 },
      "--add-note"          = { opt$cmd <- "add-note"; i <- i + 1 },
      "--list-tasks"        = { opt$cmd <- "list-tasks"; i <- i + 1 },
      "--show"              = { opt$cmd <- "show"; i <- i + 1 },
      "--export"            = { opt$cmd <- "export"; i <- i + 1 },
      "--import"            = { opt$cmd <- "import"; i <- i + 1 },
      "--preview-writeback" = { opt$cmd <- "preview"; i <- i + 1 },
      "--writeback"         = { opt$cmd <- "writeback"; i <- i + 1 },
      "--delete-task"       = { opt$cmd <- "delete"; i <- i + 1 },
      "--undo-task"         = { opt$cmd <- "undo-task"; i <- i + 1 },
      "--list-good"         = { opt$cmd <- "list-good"; i <- i + 1 },
      "--close-task"        = { opt$cmd <- "close-task"; i <- i + 1 },
      "--reopen-task"       = { opt$cmd <- "reopen-task"; i <- i + 1 },
      "--help" = { opt$cmd <- "help"; i <- i + 1 },
      {
        cat("未知参数：", a, "\n\n", sep = "")
        usage()
        quit(status = 2)
      }
    )
  }
  opt
}

opt <- parse_args(commandArgs(trailingOnly = TRUE))
if (is.null(opt$cmd) || opt$cmd == "help") {
  usage()
  quit(status = 0)
}

db_path <- if (!is.null(opt$db)) opt$db else defaultDbPath()
if (!file.exists(db_path)) {
  cat("找不到数据库：", db_path, "\n", sep = "")
  quit(status = 1)
}

# ---- 打印小工具 ----
# 中文按 2 个显示宽度算，否则表格会错位
disp_width <- function(s) nchar(as.character(s), type = "width")

pad_disp <- function(x, w) {
  s <- as.character(x)
  out <- character(length(s))
  for (j in seq_along(s)) {
    out[j] <- paste0(s[j], strrep(" ", max(0, w[j] - disp_width(s[j]))))
  }
  out
}

print_table <- function(df, headers = NULL) {
  if (is.null(df) || nrow(df) == 0) {
    cat("（没有数据）\n")
    return(invisible(NULL))
  }
  df[] <- lapply(df, function(col) {
    col <- as.character(col)
    col[is.na(col)] <- ""
    col
  })
  if (is.null(headers)) headers <- names(df)
  hdr <- as.character(headers)
  widths <- pmax(disp_width(hdr),
                 apply(df, 2, function(col) max(disp_width(col), na.rm = TRUE)))

  cat(paste(pad_disp(hdr, widths), collapse = "  "), "\n", sep = "")
  cat(strrep("-", max(widths)), "\n", sep = "")
  for (i in seq_len(nrow(df))) {
    row_vals <- unlist(df[i, , drop = TRUE], use.names = FALSE)
    cat(paste(pad_disp(row_vals, widths), collapse = "  "), "\n", sep = "")
  }
  invisible(NULL)
}

# 备注类长文本用分块打印，免得表格撑爆
print_note_blocks <- function(rows) {
  for (i in seq_len(nrow(rows))) {
    cat(sprintf("[%s] %s\n", rows$code[i], rows$name[i]))
    cat("  原：", if (nzchar(rows$old_value[i])) gsub("\n", "\n      ", rows$old_value[i]) else "（空）", "\n", sep = "")
    cat("  新：", if (nzchar(rows$new_value[i])) gsub("\n", "\n      ", rows$new_value[i]) else "（空）", "\n", sep = "")
    cat("  轮次：", rows$n_rounds[i], "\n", sep = "")
  }
  invisible(NULL)
}

confirm_or_die <- function(question) {
  if (isTRUE(opt$yes)) return(TRUE)
  if (!interactive()) {
    cat("\n非交互环境执行破坏性操作，请显式加 --yes\n")
    quit(status = 1)
  }
  ans <- readline(prompt = paste0(question, " [y/N] "))
  ans <- tolower(trimws(ans))
  ans %in% c("y", "yes")
}

fail <- function(msg) {
  cat("错误：", msg, "\n", sep = "")
  quit(status = 1)
}

# ---- 读填好的文件（csv / xlsx）----
# 写 CSV 带 UTF-8 BOM（Excel 打开中文不乱码）。
# 注意：write.csv(fileEncoding="UTF-8-BOM") 在部分 R/macOS 组合上会报 "invalid connection"，
# 所以这里自己写 BOM 字节。
write_csv_bom <- function(df, path) {
  con <- file(path, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)
  txt <- capture.output(utils::write.csv(df, row.names = FALSE, file = ""))
  writeLines(enc2utf8(txt), con, useBytes = TRUE)
  invisible(path)
}

read_fill_file <- function(path) {
  if (!file.exists(path)) fail(sprintf("找不到文件：%s", path))
  ext <- tolower(tools::file_ext(path))
  if (ext == "csv") {
    df <- utils::read.csv(path, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM",
                          check.names = FALSE, na.strings = c("", "NA"))
  } else if (ext %in% c("xlsx", "xlsm")) {
    df <- openxlsx::read.xlsx(path, check.names = FALSE)
  } else {
    fail(sprintf("只支持 .csv / .xlsx，收到：%s", ext))
  }
  names(df) <- trimws(names(df))
  df
}

# 把中文列名映射到内部列名
map_fill_columns <- function(df) {
  pick <- function(candidates) {
    hit <- candidates[candidates %in% names(df)]
    if (length(hit) == 0) return(NULL)
    df[[hit[1]]]
  }
  out <- data.frame(
    fieldid     = as.character(pick(c("唯一编号", "fieldid", "FieldID"))),
    code        = as.character(pick(c("编号", "code", "Code"))),
    name        = as.character(pick(c("品种名", "名称", "name", "Name"))),
    value_text  = as.character(pick(c("田间备注", "备注", "value_text", "note", "Note"))),
    survey_date = as.character(pick(c("调查日期", "日期", "survey_date"))),
    stringsAsFactors = FALSE
  )
  if (is.null(out$value_text)) fail("文件里没有「田间备注」列")
  out
}


# ---- 解析 --tag "维度=取值" 并应用 ----
parse_cli_tags <- function(tag_args) {
  if (is.null(tag_args) || length(tag_args) == 0) return(NULL)
  dims <- character(0); vals <- character(0)
  for (tg in tag_args) {
    parts <- strsplit(as.character(tg), "=", fixed = TRUE)[[1]]
    if (length(parts) < 2 || !nzchar(trimws(parts[1]))) {
      fail(sprintf("--tag 格式应为 维度=取值，收到：%s", tg))
    }
    dims <- c(dims, trimws(parts[1]))
    vals <- c(vals, trimws(paste(parts[-1], collapse = "=")))
  }
  data.frame(dim = dims, dim_value = vals, stringsAsFactors = FALSE)
}

survey_apply_cli_tags <- function(task_id, codes = NULL, fieldids = NULL) {
  tags <- parse_cli_tags(opt$tag)
  flag <- if (!is.null(opt$flag) && identical(opt$flag, "good")) "good" else NULL
  if (is.null(tags) && is.null(flag)) return(invisible(NULL))
  applySurveyTags(task_id, codes = codes, fieldids = fieldids, tags = tags,
                   flag = flag, db_path = db_path)
  if (!is.null(flag)) cat("已打星（整体评价=好）\n")
  if (!is.null(tags)) cat("已写入维度：", paste(tags$dim, tags$dim_value, sep = "=", collapse = ", "), "\n", sep = "")
}

# ==============================================================================
# 分发
# ==============================================================================

tryCatch({

switch(opt$cmd,

"list-exps" = {
  exps <- listSurveyExperiments(db_path, place_filter = opt$place, type_filter = opt$type)
  if (nrow(exps) == 0) {
    cat("没有符合条件的试验\n")
  } else {
    show <- data.frame(
      试验ID   = exps$experiment_id,
      试验名称 = exps$experiment_name,
      类型     = exps$experiment_type,
      编号数   = exps$n_codes,
      地点     = exps$place,
      stringsAsFactors = FALSE
    )
    print_table(show)
    cat("\n共 ", nrow(show), " 个试验\n", sep = "")
  }
  invisible(NULL)
},

"list-plots" = {
  if (is.null(opt$exp)) fail("需要 --exp <试验ID>")
  plots <- listSurveyPlots(opt$exp, db_path, place_filter = opt$place)
  show <- data.frame(
    编号   = plots$code,
    品种名 = plots$name,
    唯一编号 = plots$fieldid,
    阶段   = plots$stageid,
    重复   = plots$rp,
    地点   = plots$place,
    stringsAsFactors = FALSE
  )
  print_table(show)
  cat("\n共 ", nrow(show), " 个编号\n", sep = "")
  invisible(NULL)
},

"new" = {
  if (is.null(opt$exp)) fail("需要 --exp <试验ID>")
  if (is.null(opt$date)) fail("需要 --date <YYYY-MM-DD>")
  if (!isTRUE(opt$all) && is.null(opt$codes)) fail("需要 --codes <编号> 或 --all")
  trait_names <- if (!is.null(opt$trait)) opt$trait else SURVEY_TRAIT_COLS
  task <- createSurveyTask(opt$exp, survey_date = opt$date, stage = opt$stage,
                           codes = opt$codes, all = opt$all, place_filter = opt$place,
                           trait_names = trait_names, note = opt$note, db_path = db_path)
  cat("已建调查任务\n")
  cat("  任务ID：", task$task_id, "\n", sep = "")
  cat("  试验：", task$experiment_name, "（", task$experiment_id, "）\n", sep = "")
  cat("  期次：", if (is.null(task$stage)) "-" else task$stage,
      "　调查日期：", task$survey_date, "\n", sep = "")
  cat("  编号数：", task$n_items, "　性状：", task$trait_names, "\n", sep = "")
  cat("\n下一步：\n")
  cat("  Rscript scripts/survey_task.R --show --task ", task$task_id, "\n", sep = "")
  invisible(NULL)
},

"add-note" = {
  if (is.null(opt$task)) fail("需要 --task <任务ID>")
  if (!is.null(opt$file)) {
    mapped <- map_fill_columns(read_fill_file(opt$file))
    if (!is.null(opt$text) && all(is.na(mapped$value_text) | !nzchar(mapped$value_text))) {
      mapped$value_text <- rep(opt$text, nrow(mapped))
    }
    if (!is.null(mapped$survey_date)) {
      dates <- unique(stats::na.omit(mapped$survey_date))
      dates <- dates[nzchar(dates)]
      if (length(dates) > 0) {
        cat("提示：文件里的调查日期为 ", paste(dates, collapse = ", "),
            "，本轮仍按任务日期记录\n", sep = "")
      }
    }
    res_add <- addSurveyNotes(opt$task, mapped, db_path = db_path, force = opt$force)
    cat("已写入 ", res_add$written, " 条备注（任务 ", opt$task, "）\n", sep = "")
    if (!is.null(opt$flag) || !is.null(opt$tag)) {
      survey_apply_cli_tags(opt$task, NULL, mapped$fieldid)
    }
  } else {
    if (is.null(opt$code)) fail("需要 --code <编号> 或 --file <文件>")
    if (is.null(opt$text)) fail("需要 --text <备注文本>")
    res_add <- addSurveyNotes(opt$task,
                              data.frame(code = opt$code, value_text = opt$text,
                                         stringsAsFactors = FALSE),
                              db_path = db_path, force = opt$force)
    cat("已写入 ", res_add$written, " 条备注（任务 ", opt$task, "）\n", sep = "")
    survey_apply_cli_tags(opt$task, opt$code)
  }
  invisible(NULL)
},

"list-tasks" = {
  tasks <- listSurveyTasks(db_path, experiment_id = opt$exp, status_filter = opt$status)
  if (nrow(tasks) == 0) {
    cat("没有符合条件的调查任务\n")
  } else {
    show <- data.frame(
      任务ID = tasks$task_id,
      试验   = tasks$experiment_name,
      期次   = ifelse(is.na(tasks$stage), "-", tasks$stage),
      调查日期 = tasks$survey_date,
      进度   = paste0(tasks$n_filled, "/", tasks$n_items),
      状态   = ifelse(tasks$status == "closed", "已收工", "进行中"),
      stringsAsFactors = FALSE
    )
    print_table(show)
    cat("\n共 ", nrow(show), " 个任务", sep = "")
    n_open <- sum(tasks$status == "open")
    n_closed <- sum(tasks$status == "closed")
    cat("（进行中 ", n_open, "，已收工 ", n_closed, "）\n", sep = "")
  }
  invisible(NULL)
},

"show" = {
  if (is.null(opt$task)) fail("需要 --task <任务ID>")
  items <- listSurveyTaskItems(opt$task, db_path)
  if (nrow(items) == 0) fail(sprintf("任务 %s 不存在或没有编号", opt$task))
  vals <- getSurveyTaskValues(opt$task, db_path)
  tinfo <- listSurveyTasks(db_path)
  trow <- tinfo[tinfo$task_id == opt$task, , drop = FALSE]
  if (nrow(trow) > 0) {
    cat(sprintf("任务 %s\n", opt$task))
    cat(sprintf("  试验：%s\n", trow$experiment_name[1]))
    cat(sprintf("  期次：%s　调查日期：%s\n",
                if (is.na(trow$stage[1])) "-" else trow$stage[1], trow$survey_date[1]))
    cat(sprintf("  状态：%s\n", if (trow$status[1] == "closed") "已收工（定稿，改动需 --force）" else "进行中"))
    cat(sprintf("  进度：%d/%d 已填\n\n", trow$n_filled[1], trow$n_items[1]))
  }

  show <- data.frame(
    编号   = items$code,
    品种名 = items$name,
    备注   = vapply(seq_len(nrow(items)), function(i) {
      hit <- vals[vals$fieldid == items$fieldid[i], , drop = FALSE]
      if (nrow(hit) == 0) return("")
      paste(vapply(seq_len(nrow(hit)), function(k) {
        fmtSurveyNote(hit$value_text[k], hit$survey_date[k])
      }, character(1)), collapse = " | ")
    }, character(1)),
    状态 = items$status,
    stringsAsFactors = FALSE
  )
  print_table(show)
  cat("\n共 ", nrow(show), " 个编号，已填 ", nrow(vals), " 条\n", sep = "")
  invisible(NULL)
},

"export" = {
  if (is.null(opt$task)) fail("需要 --task <任务ID>")
  if (is.null(opt$out)) fail("需要 --out <文件.xlsx|.csv>")
  items <- listSurveyTaskItems(opt$task, db_path)
  if (nrow(items) == 0) fail(sprintf("任务 %s 不存在或没有编号", opt$task))
  task <- listSurveyTasks(db_path)
  task_row <- task[task$task_id == opt$task, , drop = FALSE]
  survey_date <- if (nrow(task_row) > 0) task_row$survey_date[1] else ""
  vals <- getSurveyTaskValues(opt$task, db_path)

  out_df <- data.frame(
    唯一编号 = items$fieldid,
    编号   = items$code,
    品种名 = items$name,
    田间备注 = vapply(seq_len(nrow(items)), function(i) {
      hit <- vals[vals$fieldid == items$fieldid[i], , drop = FALSE]
      if (nrow(hit) == 0) return("")
      paste(hit$value_text, collapse = " | ")
    }, character(1)),
    调查日期 = survey_date,
    stringsAsFactors = FALSE
  )

  ext <- tolower(tools::file_ext(opt$out))
  if (ext == "csv") {
    write_csv_bom(out_df, opt$out)
  } else {
    openxlsx::write.xlsx(out_df, opt$out, overwrite = TRUE)
  }
  cat("已导出 ", nrow(out_df), " 个编号到 ", opt$out, "\n", sep = "")
  cat("填完用 --import 导回：Rscript scripts/survey_task.R --import --task ",
      opt$task, " --file ", opt$out, "\n", sep = "")
  invisible(NULL)
},

"import" = {
  if (is.null(opt$task)) fail("需要 --task <任务ID>")
  if (is.null(opt$file)) fail("需要 --file <文件.csv|.xlsx>")
  mapped <- map_fill_columns(read_fill_file(opt$file))
  keep <- !is.na(mapped$value_text) & nzchar(trimws(mapped$value_text))
  if (!any(keep)) {
    cat("文件里没有非空的田间备注，未写入\n")
  } else {
    res_add <- addSurveyNotes(opt$task, mapped[keep, , drop = FALSE], db_path = db_path, force = opt$force)
    cat("已导入 ", res_add$written, " 条备注（任务 ", opt$task, "）\n", sep = "")
  }
  invisible(NULL)
},

"preview" = {
  if (is.null(opt$exp)) fail("需要 --exp <试验ID>")
  prev <- previewSurveyWriteBack(opt$exp, db_path = db_path, task_id = opt$task)
  if (nrow(prev) == 0) {
    cat("这个试验下还没有调查任务\n")
  } else {
    cat("=== 回写预览（不会改库）===\n")
    print_note_blocks(prev)
    n_change <- sum(nzchar(prev$new_value) & prev$old_value != prev$new_value)
    cat("\n将改动 ", n_change, " 条（其中覆盖已有备注的 ",
        sum(nzchar(prev$old_value) & prev$old_value != prev$new_value), " 条）\n", sep = "")
    cat("确认无误后执行：Rscript scripts/survey_task.R --writeback --exp ",
        opt$exp, " --yes\n", sep = "")
  }
  invisible(NULL)
},

"writeback" = {
  if (is.null(opt$exp)) fail("需要 --exp <试验ID>")
  prev <- previewSurveyWriteBack(opt$exp, db_path = db_path, task_id = opt$task)
  n_change <- sum(nzchar(prev$new_value) & prev$old_value != prev$new_value)
  if (n_change == 0) {
    cat("没有需要回写的内容\n")
  } else {
    cat("将回写 ", n_change, " 条备注到记录本（只更新，不新增行）\n", sep = "")
    if (!confirm_or_die("确认回写？")) {
      cat("已取消\n")
    } else {
      res_wb <- writeBackSurveyNotes(opt$exp, db_path = db_path, task_id = opt$task)
      cat("回写完成：更新 ", res_wb$updated, " 条，未变 ", res_wb$unchanged, " 条\n", sep = "")
    }
  }
  invisible(NULL)
},

"undo-task" = {
  if (is.null(opt$task)) fail("需要 --task <任务ID>")
  res <- undoSurveyTask(opt$task, db_path = db_path, force = opt$force,
                        preview = !isTRUE(opt$yes))
  ch <- res$changes
  cat(if (res$preview) "=== 撤销预览（不会改库）===\n" else "=== 撤销结果 ===\n")
  if (is.null(ch) || nrow(ch) == 0) {
    cat("（本轮没有编号）\n")
  } else {
    for (i in seq_len(nrow(ch))) {
      cat(sprintf("[%s] %s\n", ch$code[i], ch$name[i]))
      cat("  账本原：", if (nzchar(ch$old_value[i])) gsub("\n", "\n      ", ch$old_value[i]) else "（空）", "\n", sep = "")
      if (ch$n_removed[i] > 0) {
        cat("  将摘除：", gsub("\n", "\n      ", ch$removed[i]), "\n", sep = "")
      }
      cat("  账本新：", if (nzchar(ch$new_value[i])) gsub("\n", "\n      ", ch$new_value[i]) else "（空）", "\n", sep = "")
    }
  }
  cat("\n本轮共摘除 ", res$n_removed, " 行，账本改动 ", res$n_changed, " 个编号\n", sep = "")
  if (res$n_removed == 0) {
    cat("提示：账本里没有找到与本轮原话完全匹配的行（可能还没回写，或已被手改），本次只处理调查任务，不动账本。\n")
  }
  if (res$preview) {
    cat("确认无误后执行：Rscript scripts/survey_task.R --undo-task --task ",
        opt$task, " --yes\n", sep = "")
  } else {
    cat("已删除任务 ", opt$task, "\n", sep = "")
  }
  invisible(NULL)
},

"delete" = {
  if (is.null(opt$task)) fail("需要 --task <任务ID>")
  if (!confirm_or_die(sprintf("确认删除任务 %s（含已填的备注）？", opt$task))) {
    cat("已取消\n")
  } else {
    deleteSurveyTask(opt$task, db_path, force = opt$force)
    cat("已删除任务 ", opt$task, "\n", sep = "")
  }
  invisible(NULL)
},

"list-good" = {
  good <- listSurveyGoodMaterials(experiment_id = opt$exp, db_path = db_path)
  if (nrow(good) == 0) {
    cat("还没有判为好材料\n")
  } else {
    show <- data.frame(
      试验   = good$experiment_name,
      期次   = ifelse(is.na(good$stage), "-", good$stage),
      日期   = good$survey_date,
      编号   = good$code,
      品种名 = good$name,
      备注   = ifelse(is.na(good$note), "-", good$note),
      stringsAsFactors = FALSE
    )
    print_table(show)
    cat("\n共判出 ", nrow(show), " 份好材料\n", sep = "")
  }
  invisible(NULL)
},

"close-task" = {
  if (is.null(opt$task)) fail("需要 --task <任务ID>")
  res <- setSurveyTaskStatus(opt$task, "closed", db_path = db_path)
  cat("已收工：", res$task_id, "\n")
  cat("  试验：", res$experiment_name, "　期次：",
      if (is.null(res$stage)) "-" else res$stage, "　日期：", res$survey_date, "\n", sep = "")
  cat("  进度：", res$n_filled, "/", res$n_items, " 已填", sep = "")
  if (res$n_skipped > 0) {
    cat("，", res$n_skipped, " 个未填的已标为 skipped（有意不记，不是漏了）", sep = "")
  }
  cat("\n  这轮已定稿：再往里写值会被拦下，加 --force 可强写，或用 --reopen-task 重新打开。\n", sep = "")
  invisible(NULL)
},

"reopen-task" = {
  if (is.null(opt$task)) fail("需要 --task <任务ID>")
  res <- setSurveyTaskStatus(opt$task, "open", db_path = db_path)
  cat("已重新打开：", res$task_id, "（状态：进行中）\n", sep = "")
  cat("  进度：", res$n_filled, "/", res$n_items, " 已填\n", sep = "")
  invisible(NULL)
},

{
  fail(sprintf("未知命令：%s", opt$cmd))
}
)

}, error = function(e) {
  cat("错误：", conditionMessage(e), "\n", sep = "")
  quit(status = 1)
})
