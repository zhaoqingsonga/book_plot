# ==============================================================================
# 共享分析结果渲染模块
#
# 把原群体/株行/产比三个记录本模块里各自内嵌的「分析结果弹窗」抽成一份，
# 由「试验管理」统一调用（选试验 → 点「分析」→ 弹出完整结果）。
#
# 入参均为 reactive：
#   result    run_analysis() 返回的结果 list（含 type / trial_info / tables / plots / messages / capabilities）
#   raw_df    原始田间记录 data.frame（产比的交互式筛选重算需要）
#   exp_label 试验名（导出文件名用）
#
# 依赖的全局函数（build_analysis_zip / compute_derived_yield_columns / analyze_screening /
# default_rank_threshold / count_materials / screening_controls_ui / build_screening_summary_ui /
# getExperimentFilenameLabel）已由 app.R 的 source("shared/mod_analysis.R") 与 source("shared/helpers.R") 引入。
# ==============================================================================

analysis_result_ui <- function(ns) {
  uiOutput(ns("body"))
}

# 注意：这里不用 moduleServer() 包裹 —— 直接接收父模块的 input/output/session/ns，
# 把 output$body 等输出注册到与 showModal 同一个 session 里（与原「各模块内嵌分析」一致，
# 否则嵌套 moduleServer 的 output 在父模块 showModal 的 uiOutput 里取不到，弹窗空白）。
analysis_result_server <- function(input, output, session, ns, result, raw_df, exp_label) {
    # ---- 筛选参数交互式重算（不重跑全管道，仅产比使用） ----
    screening_result <- reactive({
      req(raw_df())
      df_derived <- tryCatch(compute_derived_yield_columns(raw_df()),
        error = function(e) raw_df())
      # 默认阈值 = 参试材料数的前 25%
      default_thr <- default_rank_threshold(df_derived)
      params <- list(
        rank_threshold_select = if (is.null(input$scr_rank_threshold_select)) default_thr else input$scr_rank_threshold_select,
        rank_threshold_plant   = if (is.null(input$scr_rank_threshold_plant)) default_thr else input$scr_rank_threshold_plant,
        exclude_lodging        = if (is.null(input$scr_exclude_lodging)) c("9-严重倒", "7-重倒") else input$scr_exclude_lodging,
        radar_top_n            = if (is.null(input$scr_radar_top_n)) 5 else input$scr_radar_top_n
      )
      tryCatch(
        do.call(analyze_screening, c(list(df = df_derived), params)),
        error = function(e) NULL
      )
    })

    output$body <- renderUI({
      req(result())
      result <- result()
      trial_info <- result$trial_info
      caps <- result$capabilities

      tabs <- list()

      # === 分析信息 Tab（三种类型统一） ===
      tabs$info <- tabPanel("分析信息", icon = icon("info-circle"),
        div(class = "p-3",
          tags$h5(paste("试验类型：", trial_info$label)),
          tags$p(trial_info$desc),
          if (length(caps$available) > 0) tagList(
            tags$h6("可用分析："),
            tags$ul(lapply(caps$available, tags$li))
          ),
          if (length(caps$unavailable) > 0) tagList(
            tags$h6("不可用分析："),
            tags$ul(class = "text-muted", lapply(caps$unavailable, tags$li))
          ),
          if (length(result$messages) > 0) lapply(result$messages, function(m) {
            div(class = if(grepl("^⚠️|跳过", m)) "alert alert-warning" else "alert alert-info",
              style = "white-space:pre-wrap;", m)
          })
        )
      )

      # === 类型分派 ===
      if (result$type == "yield_test") {
        # ---- 产量概览 ----
        if (!is.null(result$tables$yield_stats)) {
          tabs$yield <- tabPanel("产量概览", icon = icon("chart-bar"),
            div(class = "p-3",
              tags$h5("产量核心统计"),
              renderDataTable({DT::datatable(result$tables$yield_stats,
                options = list(pageLength = 5, lengthMenu = c(5, 10, 15, 20, 25), dom = 'lftip'), rownames = FALSE, class = "compact")}),
              if (isTRUE(trial_info$is_multi_site) &&
                  !is.null(result$tables$per_site_yield_stats)) {
                tagList(
                  tags$hr(), tags$h5("分地点产量核心统计"),
                  renderDataTable({DT::datatable(result$tables$per_site_yield_stats,
                    options = list(pageLength = length(trial_info$places), lengthMenu = c(5, 10, 15, 20, 25, 50), dom = 'lftip'),
                    rownames = FALSE, class = "compact")}),
                  if (!is.null(result$tables$per_site_growth_stats)) tagList(
                    tags$h5("分地点生育期统计", style = "margin-top:15px;"),
                    renderDataTable({DT::datatable(result$tables$per_site_growth_stats,
                      options = list(pageLength = length(trial_info$places), lengthMenu = c(5, 10, 15, 20, 25, 50), dom = 'lftip'),
                      rownames = FALSE, class = "compact")})
                  ),
                  if (!is.null(result$tables$per_site_increase_stats)) tagList(
                    tags$h5("分地点增产统计", style = "margin-top:15px;"),
                    renderDataTable({DT::datatable(result$tables$per_site_increase_stats,
                      options = list(pageLength = length(trial_info$places), lengthMenu = c(5, 10, 15, 20, 25, 50), dom = 'lftip'),
                      rownames = FALSE, class = "compact")})
                  )
                )
              },
              tags$hr(), tags$h5("产量与生育期分布"),
              fluidRow(
                column(6, if (!is.null(result$plots$yield_dist)) renderPlot({ result$plots$yield_dist }, height = 380)),
                column(6, if (!is.null(result$plots$yield_grade_dist)) renderPlot({ result$plots$yield_grade_dist }, height = 380))
              ),
              fluidRow(
                column(6, if (!is.null(result$plots$increase_dist)) renderPlot({ result$plots$increase_dist }, height = 380)),
                column(6, if (!is.null(result$plots$growth_dist)) renderPlot({ result$plots$growth_dist }, height = 380))
              ),
              if (isTRUE(trial_info$is_multi_site) && !is.null(result$per_site_plots)) {
                n_locs <- length(result$per_site_plots$yield_dist)
                if (n_locs > 0) {
                  col_width <- if (n_locs <= 2) 6L else if (n_locs == 3) 4L else 3L

                  plot_types <- list(
                    yield_dist    = "亩产分布",
                    yield_grade   = "产量等级分布",
                    increase_dist = "增产分布",
                    growth_dist   = "生育期分布"
                  )

                  plot_rows <- lapply(names(plot_types), function(ptype) {
                    locs <- names(result$per_site_plots[[ptype]])
                    if (length(locs) == 0) return(NULL)
                    cols <- lapply(locs, function(loc) {
                      column(col_width,
                        tags$div(style = "text-align:center; font-weight:bold; margin-bottom:4px; font-size:12px;", loc),
                        renderPlot({ result$per_site_plots[[ptype]][[loc]] }, height = 300)
                      )
                    })
                    fluidRow(cols)
                  })
                  plot_rows <- plot_rows[!vapply(plot_rows, is.null, logical(1))]

                  c(list(tags$hr(), tags$h5("分地点产量与生育期分布")), plot_rows)
                }
              },
              {
                scatter_items <- list(
                  list(plot = result$plots$scatter_growth, label = "生育期-产量"),
                  list(plot = result$plots$scatter_height, label = "株高-产量"),
                  list(plot = result$plots$scatter_grain,   label = "百粒重-产量")
                )
                valid_scatter <- scatter_items[vapply(scatter_items, function(x) !is.null(x$plot), logical(1))]
                if (length(valid_scatter) > 0) {
                  cols <- floor(12 / length(valid_scatter))
                  tagList(tags$hr(), tags$h5("性状与产量关系"),
                    fluidRow(lapply(valid_scatter, function(x) {
                      column(cols, tags$div(style = "text-align:center;font-weight:bold;font-size:12px;", x$label),
                             renderPlot({x$plot}, height = 300))
                    })))
                }
              },
              if (!is.null(result$plots$corr_matrix)) tagList(
                tags$hr(), tags$h5("性状相关性"),
                renderPlot({ result$plots$corr_matrix }, height = 420)
              ),
              tags$hr(), tags$h5("产量排名"),
              renderDataTable({DT::datatable(result$tables$yield_ranking,
                options = list(pageLength = 10, scrollX = TRUE, lengthMenu = c(5, 10, 15, 20, 25, 50), dom = 'lftip'),
                rownames = FALSE, class = "compact")}),
              if (!is.null(result$tables$cross_location_avg)) tagList(
                tags$hr(), tags$h5("各地点的平均"),
                renderDataTable({DT::datatable(result$tables$cross_location_avg,
                  options = list(pageLength = 15, scrollX = TRUE, lengthMenu = c(5, 10, 15, 20, 25, 50), dom = 'lftip'),
                  rownames = FALSE, class = "compact")})
              )
            )
          )
        }

        # ---- 性状分布 ----
        qt_nms <- grep("^quality_", names(result$plots), value = TRUE)
        if (length(qt_nms) > 0) {
          qt_sites <- names(result$per_site_quality)
          if (is.null(qt_sites) || length(qt_sites) == 0) {
            tabs$quality <- tabPanel("性状分布", icon = icon("chart-pie"),
              div(class = "p-3", tags$h5("质量性状分布"),
                do.call(fluidRow, lapply(qt_nms, function(nm) {
                  column(6, renderPlot({ result$plots[[nm]] }, height = 300))
                }))))
          } else {
            tabs$quality <- tabPanel("性状分布", icon = icon("chart-pie"),
              div(class = "p-3",
                fluidRow(
                  column(4, selectizeInput(ns("quality_site_select"), "选择地点",
                    choices = c("全部", qt_sites),
                    selected = if ("安徽宿州" %in% qt_sites) "安徽宿州" else "全部",
                    width = "100%"))),
                uiOutput(ns("quality_plots_ui"))))

            output$quality_plots_ui <- renderUI({
              req(input$quality_site_select)
              if (input$quality_site_select == "全部") {
                do.call(fluidRow, lapply(qt_nms, function(nm) {
                  column(6, renderPlot({ result$plots[[nm]] }, height = 300))
                }))
              } else {
                site <- input$quality_site_select
                site_nms <- names(result$per_site_quality[[site]])
                if (length(site_nms) > 0)
                  do.call(fluidRow, lapply(site_nms, function(nm) {
                    column(6, renderPlot({ result$per_site_quality[[site]][[nm]] }, height = 300))
                  }))
                else div(class="text-muted p-3", "该地点无质量性状数据")
              }
            })
          }
        }

        # ---- 品种筛选 ----
        if (!is.null(result$tables$promoted)) {
          scr_content <- tagList(
            tags$div(class = "card bg-light mb-3",
              tags$div(class = "card-body py-2",
                tags$h6(class = "card-title mb-2", "调整筛选参数（实时更新，无需重新分析）"),
                screening_controls_ui(ns, n_material = count_materials(raw_df()))
              )
            ),
            uiOutput(ns("screening_summary_ui")),
            tags$h5("晋级材料"),
            renderDataTable({DT::datatable(screening_result()$promoted,
              options = list(pageLength = 10, scrollX = TRUE, lengthMenu = c(5, 10, 15, 20, 25, 50), dom = 'lftip'),
              rownames = FALSE, class = "compact")})
          )

          output$screening_summary_ui <- renderUI({
            req(screening_result())
            build_screening_summary_ui(screening_result()$summary)
          })

          output$screening_select_plant_ui <- renderUI({
            req(screening_result())
            sp <- screening_result()$select_plant
            if (!is.null(sp) && nrow(sp) > 0) {
              tagList(
                tags$hr(), tags$h5("高产分离选单株"),
                tags$p(class = "text-muted small",
                  "分离材料中位次较高者，建议选单株继续观察"),
                renderDataTable({DT::datatable(sp,
                  options = list(pageLength = 10, scrollX = TRUE, lengthMenu = c(5, 10, 15, 20, 25, 50),
                    dom = 'lftip'), rownames = FALSE, class = "compact")})
              )
            }
          })

          output$screening_eliminated_ui <- renderUI({
            req(screening_result())
            el <- screening_result()$eliminated
            if (!is.null(el) && nrow(el) > 0) {
              tagList(
                tags$hr(), tags$h5("淘汰材料"),
                tags$p(class = "text-muted small",
                  "淘汰原因列显示位次不达标（含具体位次值）、分离材料、倒伏排除等淘汰理由"),
                renderDataTable({DT::datatable(el,
                  options = list(pageLength = 10, scrollX = TRUE, lengthMenu = c(5, 10, 15, 20, 25, 50),
                    dom = 'lftip'), rownames = FALSE, class = "compact")})
              )
            }
          })

          output$screening_comparison_ui <- renderUI({
            req(screening_result())
            if (!is.null(screening_result()$comparison_plot)) {
              tagList(
                tags$hr(), tags$h5("筛选前后性状对比"),
                renderPlot({ screening_result()$comparison_plot }, height = 500)
              )
            }
          })

          output$screening_radar_ui <- renderUI({
            req(screening_result())
            rd <- screening_result()$radar_plot
            if (!is.null(rd)) {
              tagList(
                tags$hr(), tags$h5("优良品种雷达图"),
                renderPlot({
                  req(rd)
                  n_varieties <- nrow(rd$data) - 2L
                  colors <- rainbow(n_varieties)
                  fmsb::radarchart(rd$data, axistype = 1,
                    title = paste0("Top ", rd$top_n, " 品种综合性能"),
                    vlabels = rd$labels, vlcex = 0.8,
                    pcol = colors, plwd = 2,
                    cglcol = "gray80", cglty = 1, cglwd = 0.8)
                  legend(x = "bottomright", legend = rd$names,
                    col = colors, lwd = 2, cex = 0.9, bty = "n")
                }, height = 500)
              )
            }
          })

          scr_content <- tagList(scr_content,
            uiOutput(ns("screening_select_plant_ui")),
            uiOutput(ns("screening_eliminated_ui")),
            uiOutput(ns("screening_comparison_ui")),
            uiOutput(ns("screening_radar_ui")),
            if (!is.null(result$tables$description)) tagList(
              tags$hr(), tags$h5("晋级材料综合性状描述"),
              tags$pre(class = "bg-light p-3",
                style = "max-height:300px;overflow-y:auto;white-space:pre-wrap;font-size:13px;",
                result$tables$description)
            )
          )

          tabs$screening <- tabPanel("品种筛选", icon = icon("filter"),
            div(class = "p-3", scr_content)
          )
        }

        # ---- 亲本分析 ----
        if (!is.null(result$tables$parent_stats)) {
          tabs$parent <- tabPanel("亲本分析", icon = icon("venus-mars"),
            div(class = "p-3",
              tags$h5("优良亲本"),
              renderDataTable({DT::datatable(result$tables$parent_stats,
                options = list(pageLength = 10, lengthMenu = c(5, 10, 15, 20, 25, 50), dom = 'lftip'), rownames = FALSE, class = "compact")}),
              tags$hr(), tags$h5("优良组合"),
              renderDataTable({DT::datatable(result$tables$cross_stats,
                options = list(pageLength = 10, lengthMenu = c(5, 10, 15, 20, 25, 50), dom = 'lftip'), rownames = FALSE, class = "compact")}),
              if (!is.null(result$plots$parent_plot)) tagList(
                tags$hr(), renderPlot({ result$plots$parent_plot }, height = 600)
              )
            )
          )
        }

        # ---- GGE 分析 ----
        if (!is.null(result$plots$gge_biplot)) {
          tabs$gge <- tabPanel("GGE分析", icon = icon("globe"),
            div(class = "p-3",
              tags$h5("GGE 双标图"), renderPlot({ result$plots$gge_biplot }, height = 500),
              tags$hr(), tags$h5("稳定性 × 产量"), renderPlot({ result$plots$gge_stability }, height = 500),
              if (!is.null(result$plots$gge_heatmap)) tagList(
                tags$hr(), tags$h5("G×E 互作热图"),
                  renderPlot({ result$plots$gge_heatmap },
                    height = if (!is.null(result$plots$gge_heatmap_height)) result$plots$gge_heatmap_height else 500)
              ),
              tags$hr(), tags$h5("基因型排名"), renderPlot({ result$plots$gge_ranking }, height = 500),
              if (!is.null(result$tables$gge_stable) && nrow(result$tables$gge_stable) > 0) tagList(
                tags$hr(), tags$h5("高产稳定基因型"),
                renderDataTable({DT::datatable(result$tables$gge_stable,
                  options = list(pageLength = 10, lengthMenu = c(5, 10, 15, 20, 25, 50), dom = 'lftip'), rownames = FALSE, class = "compact")})
              ),
              if (!is.null(result$tables$gge_unstable) && nrow(result$tables$gge_unstable) > 0) tagList(
                tags$hr(), tags$h5("高产不稳基因型（需关注）"),
                renderDataTable({DT::datatable(result$tables$gge_unstable,
                  options = list(pageLength = 10, lengthMenu = c(5, 10, 15, 20, 25, 50), dom = 'lftip'), rownames = FALSE, class = "compact")})
              )
            )
          )
        }

        # ---- 产量生育期 ----
        if (!is.null(result$plots$gge_yield_growth) && length(result$plots$gge_yield_growth) > 0) {
          tabs$yield_growth <- tabPanel("产量生育期", icon = icon("chart-line"),
            div(class = "p-3",
              lapply(names(result$plots$gge_yield_growth), function(sn) {
                local({
                  sn_local <- sn
                  tagList(
                    tags$h5(sn_local),
                    renderPlot({ result$plots$gge_yield_growth[[sn_local]] }, height = 500),
                    tags$hr()
                  )
                })
              })
            )
          )
        }

        # ---- 跨地点排名 ----
        if (!is.null(result$tables$cross_site_ranking)) {
          tabs$cross_site <- tabPanel("跨地点排名", icon = icon("map-marked-alt"),
            div(class = "p-3", tags$h5("跨地点产量排名"),
              renderDataTable({DT::datatable(result$tables$cross_site_ranking,
                options = list(pageLength = 10, scrollX = TRUE, lengthMenu = c(5, 10, 15, 20, 25, 50), dom = 'lftip'),
                rownames = FALSE, class = "compact")})
            )
          )
        }
      } else if (result$type == "population") {
        # ---- 世代分析 ----
        if (!is.null(result$tables$gen_dist)) {
          tabs$gen <- tabPanel("世代分析", icon = icon("layer-group"),
            div(class = "p-3",
              tags$h5("世代分布"),
              renderDataTable({DT::datatable(result$tables$gen_dist,
                options = list(pageLength = 10, lengthMenu = c(5, 10, 15, 20, 25, 50), dom = 'lftip'), rownames = FALSE, class = "compact")}),
              if (!is.null(result$plots$gen_dist_chart)) tagList(
                tags$hr(), renderPlot({ result$plots$gen_dist_chart }, height = 350)
              ),
              tags$hr(), tags$h5("世代晋级追踪"),
              renderDataTable({DT::datatable(result$tables$gen_track,
                options = list(pageLength = 10, lengthMenu = c(5, 10, 15, 20, 25, 50), dom = 'lftip'), rownames = FALSE, class = "compact")}),
              if (!is.null(result$plots$gen_track_chart)) tagList(
                tags$hr(), renderPlot({ result$plots$gen_track_chart }, height = 350)
              )
            )
          )
        }

        # ---- 亲本组合 ----
        if (!is.null(result$tables$cross_top)) {
          tabs$cross <- tabPanel("亲本组合", icon = icon("venus-mars"),
            div(class = "p-3",
              tags$h5("亲本组合 Top 20"),
              renderDataTable({DT::datatable(result$tables$cross_top,
                options = list(pageLength = 20, lengthMenu = c(5, 10, 15, 20, 25, 50), dom = 'lftip'), rownames = FALSE, class = "compact")}),
              if (!is.null(result$plots$cross_chart)) tagList(
                tags$hr(), renderPlot({ result$plots$cross_chart }, height = 500)
              )
            )
          )
        }

        # ---- 性状概览 ----
        if (!is.null(result$tables$trait_overview)) {
          tabs$traits <- tabPanel("性状概览", icon = icon("table"),
            div(class = "p-3",
              tags$h5("核心性状统计"),
              renderDataTable({DT::datatable(result$tables$trait_overview,
                options = list(pageLength = 10, lengthMenu = c(5, 10, 15, 20, 25, 50), dom = 'lftip'), rownames = FALSE, class = "compact")})
            )
          )
        }
      } else {
        # ---- line_selection（含单株复用） ----
        if (!is.null(result$tables$sele_overview)) {
          tabs$sele <- tabPanel("选择概况", icon = icon("check-square"),
            div(class = "p-3",
              tags$h5("选择统计"),
              renderDataTable({DT::datatable(result$tables$sele_overview,
                options = list(pageLength = 10, lengthMenu = c(5, 10, 15, 20, 25, 50), dom = 'lftip'), rownames = FALSE, class = "compact")}),
              if (!is.null(result$plots$sele_dist_chart)) tagList(
                tags$hr(), renderPlot({ result$plots$sele_dist_chart }, height = 350)
              ),
              if (!is.null(result$tables$sele_dist)) tagList(
                tags$hr(), tags$h5("选择数分布明细"),
                renderDataTable({DT::datatable(result$tables$sele_dist,
                  options = list(pageLength = 10, lengthMenu = c(5, 10, 15, 20, 25, 50), dom = 'lftip'), rownames = FALSE, class = "compact")})
              )
            )
          )
        }

        if (!is.null(result$tables$progeny_top)) {
          tabs$progeny <- tabPanel("后代分析", icon = icon("list-ol"),
            div(class = "p-3",
              tags$h5("每材料后代行数 Top 20"),
              renderDataTable({DT::datatable(result$tables$progeny_top,
                options = list(pageLength = 20, lengthMenu = c(5, 10, 15, 20, 25, 50), dom = 'lftip'), rownames = FALSE, class = "compact")}),
              if (!is.null(result$plots$progeny_chart)) tagList(
                tags$hr(), renderPlot({ result$plots$progeny_chart }, height = 400)
              )
            )
          )
        }

        if (!is.null(result$tables$morph_stats)) {
          tabs$traits <- tabPanel("形态性状", icon = icon("table"),
            div(class = "p-3",
              tags$h5("形态性状统计"),
              renderDataTable({DT::datatable(result$tables$morph_stats,
                options = list(pageLength = 10, lengthMenu = c(5, 10, 15, 20, 25, 50), dom = 'lftip'), rownames = FALSE, class = "compact")})
            )
          )
        }
      }

      # === 导出 Tab ===
      tabs$export <- tabPanel("导出", icon = icon("download"),
        div(class = "p-3", tags$h5("导出分析结果"),
          actionButton(ns("btn_prepare_export"), "点击准备导出...", icon = icon("cog"), class = "btn-primary btn-lg"))
      )

      do.call(tabsetPanel, c(list(id = ns("analysis_tabs")), unname(tabs)))
    })
    outputOptions(output, "body", suspendWhenHidden = FALSE)

    # ---- 导出 ----
    export_path <- reactiveVal(NULL)

    observeEvent(input$btn_prepare_export, {
      req(result())
      showModal(modalDialog(
        div(class="text-center p-5",
          tags$div(class="spinner-border text-primary mb-3", role="status",
            style="width:3rem;height:3rem;",
            tags$span(class="visually-hidden", "打包中...")),
          h5("正在生成压缩包..."),
          p(class="text-muted small", "PNG图表 + Excel + HTML + Markdown 报告")),
        title = NULL, size = "s", easyClose = FALSE, footer = NULL))
      shinyjs::delay(100, {
        tmp <- tempfile(fileext = ".zip")
        tryCatch({
          build_analysis_zip(result(), tmp)
          export_path(tmp)
          removeModal()
          session$sendCustomMessage("trigger_download", list(id = ns("do_export")))
        }, error = function(e) {
          removeModal()
          showNotification(paste("打包失败:", e$message), type = "error")
        })
      })
    })

    output$do_export <- downloadHandler(
      filename = function() {
        req(result())
        type_label <- switch(result()$type,
          yield_test = "产比分析",
          population = "群体分析",
          line_selection = "株行分析")
        exp_name <- getExperimentFilenameLabel(
          records = NULL, experiment_id = NULL, default_name = exp_label())
        paste0(type_label, "_", exp_name, ".zip")
      },
      content = function(file) {
        req(export_path())
        file.copy(export_path(), file)
      }
    )
    outputOptions(output, "do_export", suspendWhenHidden = FALSE)
}
