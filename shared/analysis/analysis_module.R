# ==============================================================================
# 通用分析模块「分析」
# ------------------------------------------------------------------------------
# 以「一个试验」为单位：读田间记录本 → 跑 book_plot 自带分析管线（run_analysis）
# → 落盘图表 / 数据表 / Markdown / HTML / Excel / ZIP。
#
# 与 Shiny 应用共用同一套 run_analysis() 与 save_analysis_artifacts()，
# 保证「应用里看到的」与「命令行跑的」是同一份口径。
#
# 依赖：shared/db_persistence.R、shared/mod_analysis.R
# ==============================================================================

# 记录本类型 → 中文标签
ANALYSIS_TRIAL_TYPES <- c(
  yield_test     = "产比",
  population     = "群体",
  line_selection = "株行"
)

# 记录本类型 → 记录表名
ANALYSIS_TRIAL_TABLES <- c(
  yield_test     = "yield_test_field_records",
  population     = "population_field_records",
  line_selection = "line_selection_field_records"
)

#' 列出所有可分析的试验
#'
#' @param db_path 田间记录本 SQLite 路径
#' @return data.frame：experiment_id / experiment_name / module_type / type_label / n
#' @export
analysis_list_trials <- function(db_path = defaultDbPath()) {
  con <- connectDb(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  rows <- list()
  for (tp in names(ANALYSIS_TRIAL_TABLES)) {
    tb <- ANALYSIS_TRIAL_TABLES[[tp]]
    if (!DBI::dbExistsTable(con, tb)) next
    d <- tryCatch(
      DBI::dbGetQuery(con, sprintf(
        "SELECT experiment_id, experiment_name, COUNT(*) AS n
           FROM %s
          GROUP BY experiment_id, experiment_name
          ORDER BY experiment_id", tb)),
      error = function(e) NULL)
    if (is.null(d) || nrow(d) == 0) next
    d$module_type <- tp
    d$type_label  <- unname(ANALYSIS_TRIAL_TYPES[[tp]])
    rows[[tp]] <- d
  }

  if (length(rows) == 0) {
    return(data.frame(experiment_id = character(), experiment_name = character(),
                      module_type = character(), type_label = character(), n = integer()))
  }
  out <- do.call(rbind, rows)
  out <- reset_rownames(out)
  out
}

#' 读取一个试验的田间记录
#'
#' @param experiment_id 试验 ID
#' @param module_type 记录本类型：yield_test / population / line_selection
#' @param db_path 田间记录本 SQLite 路径
#' @return data.frame（拼音列名，与 run_analysis 期望一致）
#' @export
analysis_load_trial <- function(experiment_id, module_type = "yield_test",
                                 db_path = defaultDbPath()) {
  if (!module_type %in% names(ANALYSIS_TRIAL_TYPES)) {
    stop("未知记录本类型：", module_type,
         "（可选：", paste(names(ANALYSIS_TRIAL_TYPES), collapse = " / "), "）")
  }

  # ---- other_trials 库（外部导入试验）----
  # 外部试验的 experiment_id 形如 OT_20260614153639_8880，
  # 存在 data/other_trials.sqlite 里、表结构完全不同 ⇒ 走独立的翻译层。
  # 翻译后列结构与 yield_test_field_records 兼容，下游管线无感知。
  if (grepl("^OT_", experiment_id)) {
    if (!exists("translateOtherTrial", mode = "function")) {
      ot_path <- file.path(dirname(db_path), "other_trials_loader.R")
      # loader 在 shared/ 下，不在 data/ 下 —— 按项目根找
      cand <- c("shared/other_trials_loader.R", "../shared/other_trials_loader.R")
      for (p in cand) if (file.exists(p)) { source(p); break }
    }
    ot_db <- file.path(dirname(db_path), "other_trials.sqlite")
    df <- translateOtherTrial(experiment_id, db_path = ot_db)
    if (is.null(df) || nrow(df) == 0) {
      stop("外部试验 ", experiment_id, " 没有数据")
    }
    return(df)
  }

  reader <- switch(module_type,
    yield_test     = getYieldTestFieldRecord,
    population     = getPopulationFieldRecord,
    line_selection = getLineSelectionFieldRecord
  )

  df <- reader(experiment_id, db_path = db_path)
  if (is.null(df) || nrow(df) == 0) {
    stop("试验 ", experiment_id, "（", ANALYSIS_TRIAL_TYPES[[module_type]],
         "记录本）没有田间记录")
  }
  df
}

#' 运行一个试验的完整分析并落盘
#'
#' 走 book_plot 自带管线：run_analysis() → save_analysis_artifacts()。
#' 可选传入筛选参数重跑品种筛选（与 Shiny 交互式滑块同一套参数）。
#'
#' @param experiment_id 试验 ID
#' @param module_type 记录本类型
#' @param db_path 田间记录本 SQLite 路径
#' @param out_dir 输出目录；NULL 时用「分析输出/<试验ID_类型>」
#' @param screening_params list()，传给 analyze_screening() 的参数
#'   （rank_threshold_select / rank_threshold_plant / exclude_lodging / ...）
#' @param place 只分析指定地点，NULL 表示全部地点。多点试验做单点分析时用：
#'   在**推导列计算之前**按地点过滤，位次/增产率等口径与该地点单做单点试验一致
#' @param zip_output 是否额外产出 ZIP 包
#' @param save_artifacts 是否落盘（图表 / 数据表 / 报告）。FALSE 时只算不写，
#'   用于快速查询（如命令行入口的 --json）
#' @return list(result, out_dir, files, messages)
#' @export
analysis_run <- function(experiment_id, module_type = "yield_test",
                         db_path = defaultDbPath(), out_dir = NULL,
                         screening_params = NULL, place = NULL,
                         zip_output = TRUE,
                         save_artifacts = TRUE) {

  df <- analysis_load_trial(experiment_id, module_type, db_path)

  # 地点过滤：必须在 run_analysis() 之前做，
  # 这样推导列（亩产 / 增产率 / 位次）只在该地点内计算 —— 与该地点单做单点试验同口径
  if (!is.null(place)) {
    if (!"place" %in% colnames(df)) {
      stop("试验 ", experiment_id, " 没有「地点」列，无法按地点筛选（place=", place, "）")
    }
    df <- df[df[["place"]] == place, , drop = FALSE]
    if (nrow(df) == 0) {
      stop("地点「", place, "」在本试验中没有田间记录")
    }
  }

  result <- run_analysis(df, module_type)

  # --- 可选：按传入参数重跑品种筛选（与 Shiny 滑块一致，只重跑筛选不重跑整条管线） ---
  if (!is.null(screening_params) && module_type == "yield_test") {
    base_df <- result$tables$export_data
    if (!is.null(base_df) && is.data.frame(base_df)) {
      scr <- tryCatch(
        do.call(analyze_screening, c(list(df = base_df), screening_params)),
        error = function(e) {
          message("品种筛选失败：", e$message)
          NULL
        })
      if (!is.null(scr)) {
        result$tables$promoted          <- scr$promoted
        result$tables$select_plant      <- scr$select_plant
        result$tables$eliminated        <- scr$eliminated
        result$tables$screening_summary <- scr$summary
        result$plots$comparison         <- scr$comparison_plot
        result$plots$radar              <- scr$radar_plot
      }
    }
  }

  # --- 输出目录 ---
  if (is.null(out_dir)) {
    out_dir <- file.path("分析输出", paste0(experiment_id, "_", module_type))
  }

  if (save_artifacts) {
    save_analysis_artifacts(result, out_dir)

    if (zip_output) {
      zip_path <- file.path(out_dir, "分析报告.zip")
      tryCatch({
        build_analysis_zip(result, zip_path)
      }, error = function(e) {
        message("ZIP 打包失败：", e$message)
      })
    }
  }

  files <- if (save_artifacts) {
    list.files(out_dir, recursive = TRUE, full.names = FALSE)
  } else {
    character(0)
  }

  list(
    result   = result,
    out_dir  = out_dir,
    files    = files,
    messages = result$messages
  )
}

# ==============================================================================
# JSON 输出（给脚本 / 大模型消费）
# ------------------------------------------------------------------------------
# 与 Shiny 页、命令行共用同一份 run_analysis() 结果，保证口径一致；
# 目的是让调用方（脚本、Agent）能直接拿到结构化结论，而不是自己重算。
# ==============================================================================

# 名单类表只保留关键字段：编号、名称、亲本、产量、两个基准的增产率与位次、倒伏、淘汰原因
ANALYSIS_JSON_LIST_COLS <- c(
  "stageid", "name", "ma", "pa",
  "XiaoQuChanLiang", "MuChan",
  "JiaoLinJinDuiZhaoZengChan", "JiaoPingJunDuiZhaoZengChan",
  "JiaoLinJinDuiZhaoWeiCi", "JiaoPingJunDuiZhaoWeiCi",
  "DaoFuXing", "淘汰原因"
)

#' 从表里挑字段（缺失列自动忽略，空表返回空 list）
#' @noRd
analysis_json_pick <- function(df, cols) {
  if (is.null(df) || !is.data.frame(df)) return(list())
  cols <- intersect(cols, colnames(df))
  if (length(cols) == 0) return(list())
  df[, cols, drop = FALSE]
}

#' 把分析结果整理成 JSON 友好的结构
#'
#' 与 Shiny 页、命令行共用同一份 run_analysis() 结果，保证口径一致。
#'
#' @param result run_analysis() 的返回值
#' @param experiment_id 试验 ID
#' @param module_type 记录本类型
#' @param full TRUE 时额外带上全部原始明细表（体积大）
#' @return list，可直接交给 jsonlite::toJSON()
#' @export
build_analysis_json <- function(result, experiment_id = NULL,
                                module_type = NULL, full = FALSE) {
  t  <- result$tables
  ti <- result$trial_info

  payload <- list(
    experiment_id = experiment_id,
    module_type   = module_type,
    trial_info = list(
      label      = if (!is.null(ti$label)) ti$label else "",
      desc       = if (!is.null(ti$desc)) ti$desc else "",
      places     = if (!is.null(ti$places)) as.character(ti$places) else character(0),
      n_reps     = if (!is.null(ti$n_reps)) ti$n_reps else NA,
      has_traits = isTRUE(result$has_traits)
    ),
    messages     = as.character(result$messages),
    capabilities = list(available = if (!is.null(result$capabilities))
      as.character(result$capabilities$available) else character(0)),
    yield_stats       = if (!is.null(t$yield_stats)) t$yield_stats else list(),
    increase_stats    = if (!is.null(t$increase_stats)) t$increase_stats else list(),
    screening_summary = if (!is.null(t$screening_summary)) t$screening_summary else list(),
    lists = list(
      promoted     = analysis_json_pick(t$promoted,     ANALYSIS_JSON_LIST_COLS),
      select_plant = analysis_json_pick(t$select_plant, ANALYSIS_JSON_LIST_COLS),
      eliminated   = analysis_json_pick(t$eliminated,   ANALYSIS_JSON_LIST_COLS)
    )
  )

  if (full) {
    payload$tables <- list(
      overview      = t$overview,
      yield_ranking = t$yield_ranking,
      promoted      = t$promoted,
      select_plant  = t$select_plant,
      eliminated    = t$eliminated,
      export_data   = t$export_data
    )
  }

  payload
}
