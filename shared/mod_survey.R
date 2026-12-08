# =============================================================================
# 模块: 田间调查（Survey Tasks UI）
# -----------------------------------------------------------------------------
# 三个视图：
#   1. 填值     —— 任务编号表，★ 一键标记「整体评价=好」，点备注行内改原话 + 维度
#   2. 好材料榜 —— 跨任务聚合所有 ★，可导出 CSV / Excel
#   3. 回写预览 —— 只显示有变化的行，确认后才 UPDATE 记录本
#
# 数据层全部走 shared/survey_tasks.R，界面不拼 SQL。
# 已知坑：弹窗不用嵌套 moduleServer（output 会取不到、弹窗空白），
#         本模块直接在 moduleServer 里 showModal，ns() 正常。
# =============================================================================

# 本地空值兜底（不依赖其它模块里定义的 %||%）
sv_or <- function(x, y) {
  if (is.null(x) || length(x) == 0) return(y)
  if (length(x) == 1 && (is.na(x) || !nzchar(as.character(x)))) return(y)
  x
}

# 弹窗里可编辑的维度（★ 由星星单独管，不放进下拉，避免两套写法打架）
sv_editable_dims <- function() {
  d <- listSurveyDimensions()
  d[names(d) != SURVEY_FLAG_DIM]
}

sv_status_badge <- function(status) {
  status <- as.character(status)
  label <- switch(status,
    filled  = "已填",
    skipped = "跳过",
    "未填"
  )
  cls <- switch(status,
    filled  = "survey-badge filled",
    skipped = "survey-badge skipped",
    "survey-badge pending"
  )
  span(class = cls, label)
}

# =============================================================================
# UI
# =============================================================================

survey_ui <- function(id) {
  ns <- NS(id)

  tagList(
    div(class = "tab-panel",
      h3(class = "panel-title",
        span(class = "icon", icon("clipboard-check")),
        "田间调查"
      ),
      p("先建任务（试验 + 编号 + 性状），田里点 ★ 或写原话，收工后回写记录本。",
        class = "text-muted fb-panel-intro"),

      fluidRow(
        # ========== 左侧: 任务列表 ==========
        column(3,
          div(class = "sidebar-panel",
            h5(icon("list"), " 调查任务"),

            selectInput(ns("filter_status"), "状态",
              choices = c("全部" = "all", "进行中" = "open", "已收工" = "closed"),
              selected = "open", width = "100%"
            ),

            selectInput(ns("filter_place"), "地点",
              choices = c("全部" = "", "海南三亚" = "海南三亚", "安徽宿州" = "安徽宿州"),
              selected = "海南三亚", width = "100%"
            ),

            actionButton(ns("btn_new_task"), "+ 新建调查任务",
              icon = icon("plus"), class = "btn-primary btn-sm w-100 mb-2"
            ),

            uiOutput(ns("task_list")),

            div(class = "stats-row mt-2",
              span(class = "stat-badge", textOutput(ns("task_count"), inline = TRUE)),
              span(class = "stat-text", "个任务")
            )
          )
        ),

        # ========== 右侧: 三个视图 ==========
        column(9,
          uiOutput(ns("task_header")),

          tabsetPanel(
            id = ns("view_tabs"),

            tabPanel("填值", value = "fill",
              br(),
              uiOutput(ns("fill_view"))
            ),

            tabPanel("好材料榜", value = "good",
              br(),
              div(class = "survey-toolbar",
                selectInput(ns("good_exp"), "试验",
                  choices = c("全部" = ""), width = "320px"),
                div(class = "survey-toolbar-actions",
                  downloadButton(ns("download_good_csv"), "导出 CSV",
                    class = "btn-outline-secondary btn-sm"),
                  downloadButton(ns("download_good_xlsx"), "导出 Excel",
                    class = "btn-success btn-sm")
                )
              ),
              uiOutput(ns("good_view"))
            ),

            tabPanel("回写预览", value = "writeback",
              br(),
              uiOutput(ns("writeback_view"))
            )
          )
        )
      ),

      # 行内点击 → Shiny input（不用 DT，原生 HTML）
      tags$script(HTML(sprintf("
        $(document).on('click', '.survey-item', function() {
          var id = $(this).attr('data-task-id');
          if (id && window.Shiny) {
            Shiny.setInputValue('%s', id, {priority: 'event'});
          }
        });
        $(document).on('click', '.survey-star', function(e) {
          e.stopPropagation();
          var fid = $(this).attr('data-fieldid');
          if (fid && window.Shiny) {
            Shiny.setInputValue('%s', {fieldid: fid, nonce: Date.now()}, {priority: 'event'});
          }
        });
        $(document).on('click', '.survey-note-cell', function() {
          var fid = $(this).attr('data-fieldid');
          if (fid && window.Shiny) {
            Shiny.setInputValue('%s', {fieldid: fid, nonce: Date.now()}, {priority: 'event'});
          }
        });
      ", ns("task_click"), ns("star_click"), ns("note_click"))))
    )
  )
}

# =============================================================================
# Server
# =============================================================================

survey_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    rv <- reactiveValues(
      task_id = NULL,
      page = 1,
      refresh = 0,
      modal_fieldid = NULL
    )

    page_size <- 200

    # ---------- 任务列表 ----------
    tasks <- reactive({
      rv$refresh
      df <- tryCatch(listSurveyTasks(status_filter = input$filter_status),
                     error = function(e) NULL)
      if (is.null(df) || nrow(df) == 0) return(df)
      place_filter <- sv_or(input$filter_place, "")
      if (nzchar(place_filter)) {
        keep <- grepl(place_filter, sv_or(df$place, ""), fixed = TRUE)
        df <- df[keep, , drop = FALSE]
      }
      df
    })

    output$task_count <- renderText({
      df <- tasks()
      if (is.null(df)) 0 else nrow(df)
    })

    output$task_list <- renderUI({
      df <- tasks()
      if (is.null(df) || nrow(df) == 0) {
        return(div(class = "empty-message", icon("inbox"), " 暂无调查任务"))
      }

      lapply(seq_len(nrow(df)), function(i) {
        r <- df[i, ]
        selected <- identical(rv$task_id, r$task_id)
        n_items <- as.numeric(sv_or(r$n_items, 0))
        n_filled <- as.numeric(sv_or(r$n_filled, 0))
        pct <- if (n_items > 0) round(100 * n_filled / n_items) else 0
        closed <- identical(r$status, "closed")

        div(class = paste("survey-item", if (selected) "selected" else ""),
          `data-task-id` = r$task_id,
          div(class = "survey-item-head",
            span(class = "survey-item-title",
                 sv_or(r$experiment_name, r$experiment_id)),
            span(class = paste("survey-status", if (closed) "closed" else "open"),
                 if (closed) "已收工" else "进行中")
          ),
          div(class = "survey-item-meta",
            sprintf("%s · %s", sv_or(r$stage, "未设期次"), sv_or(r$survey_date, ""))
          ),
          div(class = "survey-progress",
            div(class = "survey-progress-bar", style = sprintf("width:%d%%", pct)),
            span(class = "survey-progress-text", sprintf("%.0f/%.0f", n_filled, n_items))
          )
        )
      })
    })

    current_task <- reactive({
      req(rv$task_id)
      df <- tasks()
      if (is.null(df) || !rv$task_id %in% df$task_id) return(NULL)
      df[df$task_id == rv$task_id, , drop = FALSE][1, , drop = FALSE]
    })

    observeEvent(input$task_click, {
      rv$task_id <- input$task_click
      rv$page <- 1
    })

    # ---------- 当前任务的编号行 ----------
    rows <- reactive({
      req(rv$task_id)
      rv$refresh
      tryCatch(listSurveyTaskRows(rv$task_id), error = function(e) NULL)
    })

    # ---------- 任务头部 ----------
    output$task_header <- renderUI({
      t <- current_task()
      if (is.null(t)) {
        return(div(class = "empty-message", icon("hand-point-left"),
                   " 从左边选一个任务；还没有就点「+ 新建调查任务」"))
      }

      n_items <- as.numeric(sv_or(t$n_items, 0))
      n_filled <- as.numeric(sv_or(t$n_filled, 0))
      pct <- if (n_items > 0) round(100 * n_filled / n_items) else 0
      closed <- identical(t$status, "closed")

      div(class = "card survey-header",
        div(class = "card-body",
          div(class = "survey-header-top",
            div(
              h4(class = "survey-header-title", sv_or(t$experiment_name, t$experiment_id)),
              div(class = "survey-header-meta",
                sprintf("期次 %s · 调查日期 %s · 编号 %s",
                        sv_or(t$stage, "未设"),
                        sv_or(t$survey_date, "—"),
                        sv_or(t$experiment_id, "—"))
              )
            ),
            div(class = "survey-header-actions",
              actionButton(ns("btn_toggle_status"),
                if (closed) "重新打开" else "收工",
                icon = icon(if (closed) "lock-open" else "flag-checkered"),
                class = if (closed) "btn-outline-primary btn-sm" else "btn-outline-secondary btn-sm"
              ),
              actionButton(ns("btn_writeback_now"), "回写记录本",
                icon = icon("file-export"), class = "btn-primary btn-sm"
              )
            )
          ),
          div(class = "survey-progress survey-progress-lg",
            div(class = "survey-progress-bar", style = sprintf("width:%d%%", pct)),
            span(class = "survey-progress-text",
                 sprintf("%.0f/%.0f 已填（%d%%）", n_filled, n_items, pct))
          )
        )
      )
    })

    # ---------- 收工 / 重新打开 ----------
    observeEvent(input$btn_toggle_status, {
      t <- current_task()
      req(t)
      target <- if (identical(t$status, "closed")) "open" else "closed"
      tryCatch({
        setSurveyTaskStatus(t$task_id, target)
        # 收工后如果还按「进行中」筛，任务会从左边消失；自动切到全部
        if (target == "closed" && identical(sv_or(input$filter_status, ""), "open")) {
          updateSelectInput(session, "filter_status", selected = "all")
        }
        if (target == "open" && identical(sv_or(input$filter_status, ""), "closed")) {
          updateSelectInput(session, "filter_status", selected = "all")
        }
        rv$refresh <- rv$refresh + 1
        showNotification(
          if (target == "closed") "已收工：没填的编号标成「跳过」" else "已重新打开",
          type = "message"
        )
      }, error = function(e) showNotification(e$message, type = "error"))
    })

    # ---------- ★ 一键标记 ----------
    observeEvent(input$star_click, {
      req(rv$task_id)
      t <- current_task()
      if (!is.null(t) && identical(t$status, "closed")) {
        showNotification("任务已收工，先点「重新打开」", type = "warning")
        return()
      }
      fid <- input$star_click$fieldid
      rr <- rows()
      if (is.null(rr)) return()
      pos <- match(fid, rr$fieldid)
      if (is.na(pos)) return()
      cur_good <- isTRUE(as.logical(rr$is_good[pos]))

      tryCatch({
        setSurveyItemFlag(rv$task_id, fid, !cur_good)
        rv$refresh <- rv$refresh + 1
        showNotification(if (cur_good) "已取消 ★" else "已标 ★（表现好）", type = "message")
      }, error = function(e) showNotification(e$message, type = "error"))
    })

    # ---------- 备注弹窗 ----------
    observeEvent(input$note_click, {
      req(rv$task_id)
      t <- current_task()
      if (!is.null(t) && identical(t$status, "closed")) {
        showNotification("任务已收工，先点「重新打开」", type = "warning")
        return()
      }
      fid <- input$note_click$fieldid
      rr <- rows()
      if (is.null(rr)) return()
      pos <- match(fid, rr$fieldid)
      if (is.na(pos)) return()
      r <- rr[pos, , drop = FALSE]

      tags_now <- getSurveyItemTags(rv$task_id, fid)
      dict <- sv_editable_dims()
      rv$modal_fieldid <- fid

      dim_inputs <- lapply(seq_along(dict), function(i) {
        d <- names(dict)[i]
        cur <- tags_now$dim_value[tags_now$dim == d]
        cur <- if (length(cur) > 0) cur[1] else ""
        selectInput(ns(paste0("dim_", i)), d,
          choices = c("（不填）" = "", stats::setNames(dict[[i]], dict[[i]])),
          selected = cur, width = "100%"
        )
      })

      showModal(modalDialog(
        title = sprintf("编号 %s · %s", r$code, sv_or(r$name, "—")),
        size = "m",
        easyClose = TRUE,
        textAreaInput(ns("note_text"), "田间备注（原话，一个字都不用删）",
          value = sv_or(r$note, ""), rows = 3, width = "100%"
        ),
        div(class = "survey-dim-grid", dim_inputs),
        p(class = "text-muted small",
          "维度只是给这句话拆标签，原话永远完整保留；★ 用表格里的星星，不在这里改。"),
        footer = tagList(
          modalButton("取消"),
          actionButton(ns("btn_save_note"), "保存", class = "btn-primary")
        )
      ))
    })

    observeEvent(input$btn_save_note, {
      req(rv$task_id, rv$modal_fieldid)
      fid <- rv$modal_fieldid
      txt <- trimws(sv_or(input$note_text, ""))

      dict <- sv_editable_dims()
      dims <- vapply(seq_along(dict), function(i) {
        as.character(sv_or(input[[paste0("dim_", i)]], ""))
      }, character(1))
      tags_new <- data.frame(dim = names(dict), dim_value = dims, stringsAsFactors = FALSE)
      tags_new <- tags_new[nzchar(tags_new$dim_value), , drop = FALSE]

      tryCatch({
        addSurveyNotes(rv$task_id,
          data.frame(fieldid = fid, value_text = txt, stringsAsFactors = FALSE))
        replaceSurveyItemTags(rv$task_id, fid, tags_new)
        removeModal()
        rv$refresh <- rv$refresh + 1
        showNotification(if (nzchar(txt)) "已保存" else "已清空本编号的备注", type = "message")
      }, error = function(e) showNotification(e$message, type = "error"))
    })

    # ---------- 视图 1: 填值 ----------
    output$fill_view <- renderUI({
      t <- current_task()
      if (is.null(t)) return(NULL)
      rr <- rows()
      if (is.null(rr)) return(div(class = "text-muted", "加载中…"))
      if (nrow(rr) == 0) return(div(class = "empty-message", icon("inbox"), " 这个任务没有编号"))

      total <- nrow(rr)
      pages <- max(1, ceiling(total / page_size))
      page <- min(max(1, rv$page), pages)
      idx <- ((page - 1) * page_size + 1):min(total, page * page_size)
      rr <- rr[idx, , drop = FALSE]

      head <- tags$thead(tags$tr(
        tags$th("编号"), tags$th("品种名"), tags$th("阶段号"),
        tags$th("★"), tags$th("田间备注"), tags$th("轮次"), tags$th("状态")
      ))

      body <- tags$tbody(lapply(seq_len(nrow(rr)), function(i) {
        r <- rr[i, ]
        good <- isTRUE(as.logical(r$is_good))
        note <- sv_or(r$note, "")
        tags$tr(
          class = paste("survey-row",
            if (good) "survey-flag-good" else "",
            if (!identical(as.character(r$status), "filled")) "survey-row-muted" else ""
          ),
          tags$td(class = "survey-code", r$code),
          tags$td(sv_or(r$name, "—")),
          tags$td(class = "text-muted", sv_or(r$stageid, "—")),
          tags$td(
            tags$button(type = "button",
              class = paste("survey-star", if (good) "on" else ""),
              `data-fieldid` = r$fieldid,
              title = if (good) "取消 ★" else "标 ★（表现好）",
              if (good) "⭐" else "☆"
            )
          ),
          tags$td(class = "survey-note-cell", `data-fieldid` = r$fieldid,
            if (nzchar(note)) note else span(class = "text-muted", "点击写备注")
          ),
          tags$td(class = "text-muted", as.integer(sv_or(r$n_rounds, 0))),
          tags$td(sv_status_badge(r$status))
        )
      }))

      div(
        div(class = "survey-grid-wrap",
          tags$table(class = "survey-grid", head, body)
        ),
        if (pages > 1) {
          div(class = "survey-pager",
            actionButton(ns("btn_prev_page"), "上一页", icon = icon("chevron-left"),
                         class = "btn-outline-secondary btn-sm"),
            span(sprintf("第 %d / %d 页（共 %d 个编号）", page, pages, total)),
            actionButton(ns("btn_next_page"), "下一页", icon = icon("chevron-right"),
                         class = "btn-outline-secondary btn-sm")
          )
        }
      )
    })

    observeEvent(input$btn_prev_page, {
      rv$page <- max(1, rv$page - 1)
    })
    observeEvent(input$btn_next_page, {
      rr <- rows()
      if (is.null(rr)) return()
      pages <- max(1, ceiling(nrow(rr) / page_size))
      rv$page <- min(pages, rv$page + 1)
    })

    # ---------- 视图 2: 好材料榜 ----------
    good_all <- reactive({
      rv$refresh
      tryCatch(listSurveyGoodMaterials(), error = function(e) NULL)
    })

    observe({
      df <- good_all()
      if (is.null(df) || nrow(df) == 0) {
        updateSelectInput(session, "good_exp", choices = c("全部" = ""))
        return()
      }
      label <- sprintf("%s（%s）", df$experiment_name, df$experiment_id)
      keep <- !duplicated(df$experiment_id)
      updateSelectInput(session, "good_exp",
        choices = c("全部" = "", stats::setNames(df$experiment_id[keep], label[keep])))
    })

    good_df <- reactive({
      df <- good_all()
      if (is.null(df) || nrow(df) == 0) return(df)
      exp_id <- sv_or(input$good_exp, "")
      if (nzchar(exp_id)) df <- df[df$experiment_id == exp_id, , drop = FALSE]
      df
    })

    output$good_view <- renderUI({
      df <- good_df()
      if (is.null(df) || nrow(df) == 0) {
        return(div(class = "empty-message", icon("star"),
                   " 还没有 ★ 好材料。去「填值」页点星星。"))
      }

      head <- tags$thead(tags$tr(
        tags$th("试验"), tags$th("期次"), tags$th("日期"),
        tags$th("编号"), tags$th("品种名"), tags$th("★"), tags$th("原话")
      ))
      body <- tags$tbody(lapply(seq_len(nrow(df)), function(i) {
        r <- df[i, ]
        tags$tr(
          tags$td(sv_or(r$experiment_name, r$experiment_id)),
          tags$td(class = "text-muted", sv_or(r$stage, "—")),
          tags$td(class = "text-muted", sv_or(r$survey_date, "—")),
          tags$td(class = "survey-code", r$code),
          tags$td(sv_or(r$name, "—")),
          tags$td("⭐"),
          tags$td(sv_or(r$note, "—"))
        )
      }))

      div(
        div(class = "survey-grid-wrap",
          tags$table(class = "survey-grid", head, body)
        ),
        p(class = "text-muted small mt-2", sprintf("共 %d 份好材料", nrow(df)))
      )
    })

    good_export_df <- reactive({
      df <- good_df()
      req(df)
      data.frame(
        试验 = df$experiment_name,
        期次 = sv_or(df$stage, ""),
        日期 = df$survey_date,
        编号 = df$code,
        品种名 = df$name,
        评价 = "★ 好",
        原话 = sv_or(df$note, ""),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    })

    output$download_good_csv <- downloadHandler(
      filename = function() paste0("好材料榜_", format(Sys.Date(), "%Y%m%d"), ".csv"),
      content = function(file) {
        utils::write.csv(good_export_df(), file, row.names = FALSE, fileEncoding = "UTF-8")
      }
    )

    output$download_good_xlsx <- downloadHandler(
      filename = function() paste0("好材料榜_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content = function(file) {
        openxlsx::write.xlsx(good_export_df(), file, overwrite = TRUE)
      }
    )

    # ---------- 视图 3: 回写预览 ----------
    preview_df <- reactive({
      t <- current_task()
      req(t)
      rv$refresh
      tryCatch(previewSurveyWriteBack(t$experiment_id, task_id = t$task_id),
               error = function(e) NULL)
    })

    output$writeback_view <- renderUI({
      t <- current_task()
      if (is.null(t)) return(NULL)
      df <- preview_df()
      if (is.null(df)) return(div(class = "text-muted", "加载中…"))

      changed <- df[nzchar(df$new_value) &
                    (is.na(df$old_value) | df$old_value != df$new_value), , drop = FALSE]

      if (nrow(changed) == 0) {
        return(div(class = "empty-message", icon("check-circle"),
          " 记录本已经是最新的，没有需要回写的行"))
      }

      head <- tags$thead(tags$tr(
        tags$th("编号"), tags$th("品种名"), tags$th("原备注"), tags$th("新备注"), tags$th("轮次")
      ))
      body <- tags$tbody(lapply(seq_len(nrow(changed)), function(i) {
        r <- changed[i, ]
        tags$tr(
          tags$td(class = "survey-code", r$code),
          tags$td(sv_or(r$name, "—")),
          tags$td(class = "survey-diff-old",
            if (nzchar(sv_or(r$old_value, ""))) r$old_value else span(class = "text-muted", "（空）")
          ),
          tags$td(class = "survey-diff-new", r$new_value),
          tags$td(class = "text-muted", as.integer(sv_or(r$n_rounds, 0)))
        )
      }))

      div(
        div(class = "survey-toolbar",
          div(sprintf("有 %d 行会变化", nrow(changed))),
          div(class = "survey-toolbar-actions",
            actionButton(ns("btn_confirm_writeback"), "确认回写记录本",
              icon = icon("file-export"), class = "btn-primary btn-sm")
          )
        ),
        div(class = "survey-grid-wrap",
          tags$table(class = "survey-grid", head, body)
        ),
        p(class = "text-muted small mt-2",
          "只 UPDATE 记录本的「田间备注」列，不插行、不动其它性状。")
      )
    })

    observeEvent(input$btn_confirm_writeback, {
      t <- current_task()
      req(t)
      tryCatch({
        res <- writeBackSurveyNotes(t$experiment_id, task_id = t$task_id)
        rv$refresh <- rv$refresh + 1
        showNotification(
          sprintf("已回写 %d 行（未变化 %d 行）", res$updated, res$unchanged),
          type = "message"
        )
      }, error = function(e) showNotification(e$message, type = "error"))
    })

    # 头部快捷回写 = 切到预览页（不直接写，保持手动确认）
    observeEvent(input$btn_writeback_now, {
      updateTabsetPanel(session, "view_tabs", selected = "writeback")
    })

    # ---------- 新建任务 ----------
    observeEvent(input$btn_new_task, {
      exps <- tryCatch(
        listSurveyExperiments(place_filter = {
          p <- sv_or(input$filter_place, "")
          if (nzchar(p)) p else NULL
        }),
        error = function(e) NULL
      )
      if (is.null(exps) || nrow(exps) == 0) {
        showNotification("这个地点下没有可用试验，先把地点改成「全部」试试", type = "warning")
        return()
      }

      choices <- stats::setNames(
        exps$experiment_id,
        sprintf("%s（%s · %.0f 个编号）",
                exps$experiment_name, exps$experiment_id, exps$n_codes)
      )

      showModal(modalDialog(
        title = "新建调查任务",
        size = "l",
        easyClose = TRUE,
        selectizeInput(ns("new_exp"), "试验", choices = choices, width = "100%"),
        radioButtons(ns("new_scope"), "调查范围",
          choices = c("全部编号" = "all", "指定编号" = "codes"),
          selected = "all", inline = TRUE
        ),
        conditionalPanel(
          sprintf("input['%s'] == 'codes'", ns("new_scope")),
          textInput(ns("new_codes"), "编号",
            placeholder = "例如 1-16,20（逗号分隔，支持 a-b 区间）", width = "100%")
        ),
        fluidRow(
          column(6, dateInput(ns("new_date"), "调查日期", value = Sys.Date(), width = "100%")),
          column(6, textInput(ns("new_stage"), "期次（可空）",
            placeholder = "例如 田间表现 / 花期", width = "100%"))
        ),
        p(class = "text-muted small",
          "性状目前只有「田间备注」。建好后在填值页点 ★ 或写原话。"),
        footer = tagList(
          modalButton("取消"),
          actionButton(ns("btn_create_task"), "创建任务", class = "btn-primary")
        )
      ))
    })

    observeEvent(input$btn_create_task, {
      req(input$new_exp)
      scope_all <- identical(input$new_scope, "all")
      if (!scope_all && !nzchar(trimws(sv_or(input$new_codes, "")))) {
        showNotification("选了「指定编号」就得填编号", type = "warning")
        return()
      }

      tryCatch({
        res <- createSurveyTask(
          experiment_id = input$new_exp,
          survey_date = as.character(input$new_date),
          stage = {
            s <- trimws(sv_or(input$new_stage, ""))
            if (nzchar(s)) s else NULL
          },
          codes = if (scope_all) NULL else input$new_codes,
          all = scope_all
        )
        removeModal()

        # 新任务可能被当前筛选挡住，切到「全部 / 全部地点」保证看得见
        updateSelectInput(session, "filter_status", selected = "all")
        updateSelectInput(session, "filter_place", selected = "")
        rv$task_id <- res$task_id
        rv$page <- 1
        rv$refresh <- rv$refresh + 1

        showNotification(sprintf("已建任务：%d 个编号", res$n_items), type = "message")
      }, error = function(e) {
        showNotification(e$message, type = "error", duration = 10)
      })
    })
  })
}
