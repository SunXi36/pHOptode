# ===========================================================================
# pHOptode - Shiny Application
# Interactive GUI for planar optode pH image processing
# Author: Xi Sun, Yunnan Academy of Agricultural Sciences (sunxi_36@163.com)
# ===========================================================================

#' Launch the pHOptode Shiny application
#'
#' @export
run_pHOptode <- function() {
  app_dir <- system.file("shiny", package = "pHOptode")
  if (app_dir == "") {
    app_dir <- file.path(getwd(), "inst", "shiny")
  }
  shiny::runApp(app_dir, display.mode = "normal")
}

# Color palette choices
COLOR_PALETTES <- list(
  "Viridis (perceptually uniform)" = "viridis",
  "Inferno"     = "inferno",
  "Magma"       = "magma",
  "Plasma"      = "plasma",
  "Cividis"     = "cividis",
  "Rainbow"     = "rainbow",
  "Terrain"     = "terrain",
  "Heat (red-yellow)" = "heat",
  "Blue-Red"    = "bluered"
)

get_palette <- function(name, n = 100) {
  switch(name,
    viridis  = viridisLite::viridis(n),
    inferno  = viridisLite::inferno(n),
    magma    = viridisLite::magma(n),
    plasma   = viridisLite::plasma(n),
    cividis  = viridisLite::cividis(n),
    rainbow  = rev(grDevices::rainbow(n, start = 0, end = 4/6)),
    terrain  = grDevices::terrain.colors(n),
    heat     = grDevices::heat.colors(n, rev = TRUE),
    bluered  = grDevices::colorRampPalette(c("blue", "white", "red"))(n),
    viridisLite::viridis(n)
  )
}

# ===========================================================================
# UI Definition
# ===========================================================================

#' @export
pHOptode_ui <- function() {
  shiny::fluidPage(
    shiny::tags$head(
      shiny::tags$style(shiny::HTML("
        .well { background-color: #f8f9fa; }
        .btn-primary { background-color: #337ab7; }
        .tab-content { padding-top: 15px; }
        .param-table { font-size: 12px; }
        .status-ready { color: green; font-weight: bold; }
        .status-waiting { color: orange; }
        .plot-container { border: 1px solid #ddd; border-radius: 4px; padding: 5px; }
        .step-number {
          display: inline-block; width: 28px; height: 28px;
          background: #337ab7; color: white; border-radius: 50%;
          text-align: center; line-height: 28px; margin-right: 8px;
          font-weight: bold;
        }
        .highlight-row { background-color: #fff3cd !important; font-weight: bold; }
        .filled-row { background-color: #d4edda !important; }
      "))
    ),

    shiny::titlePanel(
      shiny::div("pHOptode - 平面光极pH高分辨率成像处理系统"),
      windowTitle = "pHOptode v1.0"
    ),

    shiny::tabsetPanel(
      id = "main_tabs", type = "pills",

      # ================================================================
      # TAB 1: Image Loading, Channel Selection, Resolution, and Cropping
      # ================================================================
      shiny::tabPanel(
        title = shiny::span(shiny::span(class = "step-number", "1"), "图像加载与裁剪"),
        value = "tab_load",
        shiny::sidebarLayout(
          shiny::sidebarPanel(
            width = 3,
            shiny::h4("1. 加载荧光图像"),
            shiny::fileInput("image_file", "选择图像文件",
              accept = c(".jpg", ".jpeg", ".png", ".tif", ".tiff", ".bmp"),
              placeholder = "未选择文件"),
            shiny::hr(),

            shiny::h4("2. 选择通道"),
            shiny::p(shiny::em("指示通道: HPTS、荧光素衍生物为绿波段）")),
            shiny::p(shiny::em("参比通道: 二苯基蒽、苝等为蓝波段，Ru(dpp)3为红波段")),
            shiny::fluidRow(
              shiny::column(6,
                shiny::selectInput("indicator_band", "指示通道 (Indicator)",
                  choices = c("Red (1)" = 1, "Green (2)" = 2, "Blue (3)" = 3),
                  selected = 2)
              ),
              shiny::column(6,
                shiny::selectInput("reference_band", "参比通道 (Reference)",
                  choices = c("Red (1)" = 1, "Green (2)" = 2, "Blue (3)" = 3),
                  selected = 3)
              )
            ),
            shiny::hr(),

            shiny::h4("3. 设置分辨率"),
            shiny::p(shiny::em("输入已知的像素数与其对应的实际距离")),
            shiny::fluidRow(
              shiny::column(6,
                shiny::numericInput("known_pixels", "像素数 (px)",
                  value = 1300, min = 1, step = 100)
              ),
              shiny::column(6,
                shiny::numericInput("known_mm", "实际距离 (mm)",
                  value = 100, min = 0.1, step = 1)
              )
            ),
            shiny::verbatimTextOutput("resolution_display"),
            shiny::hr(),

            shiny::h4("4. 裁剪校准曲线图像"),
            shiny::p(shiny::em("在右侧主图上拖拽矩形选框，框选含校准点的有效区域")),
            shiny::actionButton("btn_apply_crop", "应用裁剪",
              icon = shiny::icon("crop"), width = "100%"),
            shiny::actionButton("btn_reset_crop_tab1", "重置裁剪",
              icon = shiny::icon("undo"), width = "100%"),
            shiny::hr(),

            shiny::h4("5. 图像信息"),
            shiny::verbatimTextOutput("image_info"),
            shiny::hr(),

            shiny::actionButton("btn_confirm_setup", "确认设置，进入校准",
              icon = shiny::icon("arrow-right"),
              class = "btn-primary btn-lg",
              width = "100%")
          ),
          shiny::mainPanel(
            width = 9,
            shiny::h4("图像预览 — 拖拽选取裁剪区域"),
            shiny::div(class = "plot-container",
              shiny::plotOutput("preview_plot", height = "500px",
                brush = shiny::brushOpts(id = "preview_brush",
                                         resetOnNew = TRUE),
                click = "preview_plot_click",
                dblclick = "preview_plot_dblclick")
            ),
            shiny::p(shiny::em("提示：拖拽鼠标框选校准点的有效区域，点击'应用裁剪'按钮裁剪。只保留含校准点条带的区域。")),
            shiny::br(),
            shiny::fluidRow(
              shiny::column(4,
                shiny::h5("指示通道"),
                shiny::plotOutput("preview_indicator", height = "200px")
              ),
              shiny::column(4,
                shiny::h5("参比通道"),
                shiny::plotOutput("preview_reference", height = "200px")
              ),
              shiny::column(4,
                shiny::h5("Ratio (指示/参比)"),
                shiny::plotOutput("preview_ratio", height = "200px")
              )
            )
          )
        )
      ),

      # ================================================================
      # TAB 2: Calibration Curve (输入pH表 → 依次点击取强度 → 拟合)
      # ================================================================
      shiny::tabPanel(
        title = shiny::span(shiny::span(class = "step-number", "2"), "校准曲线"),
        value = "tab_calibration",
        shiny::sidebarLayout(
          shiny::sidebarPanel(
            width = 3,
            shiny::h4("步骤1: 输入已知pH序列"),
            shiny::p(shiny::em("一行一个值，或用逗号分隔。建议按低pH到高pH排列。")),
            shiny::textAreaInput("cal_pH_input", "pH值序列",
              value = "2.43\n3.24\n3.94\n4.33\n4.73\n5.25\n5.73\n6.54\n6.92\n7.32\n7.60",
              rows = 6, placeholder = "每行一个pH值，如：\n2.43\n3.24\n3.94"),
            shiny::fluidRow(
              shiny::column(6,
                shiny::numericInput("cal_buffer_mm", "取值半径 (mm)",
                  value = 2, min = 0.1, step = 0.5)
              ),
              shiny::column(6,
                shiny::br(),
                shiny::actionButton("btn_gen_cal_table", "生成校准表",
                  icon = shiny::icon("table"),
                  class = "btn-primary", width = "100%")
              )
            ),
            shiny::hr(),

            shiny::h4("步骤2: 依次点击取强度"),
            shiny::p(shiny::strong("当前: "), shiny::span(shiny::textOutput("cal_progress", inline = TRUE))),
            shiny::p(shiny::em("在右侧Ratio图像上按pH从低到高依次点击各校准点。")),
            shiny::actionButton("btn_undo_cal_click", "撤销上一个点",
              icon = shiny::icon("undo"), width = "100%"),
            shiny::actionButton("btn_reset_cal_table", "重置校准表",
              icon = shiny::icon("trash"), width = "100%"),
            shiny::hr(),

            shiny::h4("步骤3: 拟合"),
            shiny::selectInput("fit_model", "拟合模型",
              choices = c(
                "Single Boltzmann (单Sigmoid)" = "single",
                "Double Boltzmann (双Sigmoid)" = "double"
              ),
              selected = "single"),
            shiny::selectInput("dynamic_range_type", "动态范围定义",
              choices = c(
                "10%~90% 归一化响应" = "10_90",
                "20%~80% 归一化响应" = "20_80"
              ),
              selected = "10_90"),
            shiny::actionButton("btn_fit", "执行拟合",
              icon = shiny::icon("chart-line"),
              class = "btn-success", width = "100%"),

            shiny::hr(),
            shiny::conditionalPanel(
              condition = "output.fit_done == true",
              shiny::h5("拟合结果"),
              shiny::verbatimTextOutput("fit_summary"),
              shiny::actionButton("btn_confirm_cal", "确认校准，进入样品制图",
                icon = shiny::icon("arrow-right"),
                class = "btn-success", width = "100%")
            )
          ),
          shiny::mainPanel(
            width = 9,
            shiny::fluidRow(
              shiny::column(6,
                shiny::h4("Ratio 图像 — 依次点击各校准点"),
                shiny::div(class = "plot-container",
                  shiny::plotOutput("cal_ratio_plot", height = "450px",
                    click = "cal_ratio_click")
                ),
                shiny::p(shiny::em("提示：已编号的红圈 = 已取点。蓝十字 = 上次点击位置。"))
              ),
              shiny::column(6,
                shiny::h4("校准数据表"),
                shiny::div(style = "max-height:300px; overflow-y:auto;",
                  shiny::tableOutput("cal_data_table")
                ),
                shiny::p(shiny::htmlOutput("cal_table_status")),
                shiny::hr(),
                shiny::h4("校准曲线"),
                shiny::div(class = "plot-container",
                  shiny::plotOutput("cal_fit_plot", height = "300px")
                ),
                shiny::conditionalPanel(
                  condition = "output.fit_done == true",
                  shiny::div(
                    style = "background:#f0f8ff; border:1px solid #4a90d9; border-radius:6px; padding:10px; margin-top:8px;",
                    shiny::h5(shiny::icon("ruler"), " 动态范围",
                      style = "margin-top:0; color:#2c5f9e;"),
                    shiny::uiOutput("dynamic_range_info")
                  ),
                  shiny::div(class = "param-table", style = "margin-top:8px;",
                    shiny::tableOutput("cal_params_table")
                  )
                )
              )
            )
          )
        )
      ),

      # ================================================================
      # TAB 3: Sample pH Distribution Map
      # ================================================================
      shiny::tabPanel(
        title = shiny::span(shiny::span(class = "step-number", "3"), "样品pH分布图"),
        value = "tab_pHmap",
        shiny::sidebarLayout(
          shiny::sidebarPanel(
            width = 3,

            # --- 1. Load sample image ---
            shiny::h4("1. 加载样品荧光图像"),
            shiny::p(shiny::em("加载与校准图像相同通道配置的样品荧光图像。")),
            shiny::fileInput("sample_image_file", "选择样品图像文件",
              accept = c(".jpg", ".jpeg", ".png", ".tif", ".tiff", ".bmp"),
              placeholder = "未选择文件"),
            shiny::p(shiny::strong("通道: "), shiny::textOutput("tab3_channel_info", inline = TRUE)),
            shiny::p(shiny::strong("分辨率: "), shiny::textOutput("tab3_resolution_info", inline = TRUE)),
            shiny::hr(),

            # --- 2. Optional crop sample image ---
            shiny::h4("2. 裁剪样品图像（可选）"),
            shiny::p(shiny::em("在上方预览图上拖拽选框裁剪感兴趣区域。")),
            shiny::actionButton("btn_sample_crop_apply", "应用裁剪",
              icon = shiny::icon("crop"), width = "100%"),
            shiny::actionButton("btn_sample_crop_reset", "重置裁剪",
              icon = shiny::icon("undo"), width = "100%"),
            shiny::hr(),

            # --- 3. Compute pH ---
            shiny::h4("3. 计算pH分布图"),
            shiny::p(shiny::em("使用Tab 2的校准参数计算样品图像的全图pH。")),
            shiny::actionButton("btn_compute_pH", "计算pH分布图",
              icon = shiny::icon("calculator"),
              class = "btn-success btn-lg", width = "100%"),
            shiny::hr(),

            # --- Rotate pH map ---
            shiny::h4("4. 旋转"),
            shiny::fluidRow(
              shiny::column(6, shiny::actionButton("btn_rotate_0", "0\u00B0", width = "100%")),
              shiny::column(6, shiny::actionButton("btn_rotate_90", "90\u00B0\u21BA", width = "100%"))
            ),
            shiny::fluidRow(
              shiny::column(6, shiny::actionButton("btn_rotate_180", "180\u00B0", width = "100%")),
              shiny::column(6, shiny::actionButton("btn_rotate_270", "270\u00B0\u21BB", width = "100%"))
            ),
            shiny::hr(),

            # --- Crop pH map ---
            shiny::h4("5. 裁剪pH图"),
            shiny::p("在下方pH图上拖拽矩形选框进行裁剪"),
            shiny::actionButton("btn_crop", "应用裁剪",
              icon = shiny::icon("crop"), width = "100%"),
            shiny::actionButton("btn_reset_crop", "重置裁剪",
              icon = shiny::icon("undo"), width = "100%"),
            shiny::hr(),

            # --- Colorbar ---
            shiny::h4("Colorbar 设置"),
            shiny::fluidRow(
              shiny::column(6, shiny::numericInput("cb_min", "最小值 (pH)", value = 4.0, step = 0.1)),
              shiny::column(6, shiny::numericInput("cb_max", "最大值 (pH)", value = 7.5, step = 0.1))
            ),
            shiny::selectInput("cb_palette", "颜色方案",
              choices = names(COLOR_PALETTES),
              selected = "Viridis (perceptually uniform)"),
            shiny::sliderInput("cb_ncolors", "颜色数量",
              min = 10, max = 200, value = 100, step = 10),
            shiny::checkboxInput("cb_reverse", "反转颜色", value = FALSE),
            shiny::hr(),

            # --- Export ---
            shiny::h4("导出"),
            shiny::actionButton("btn_export_map", "导出pH栅格 (GeoTIFF)",
              icon = shiny::icon("download"), width = "100%"),
            shiny::br(), shiny::br(),
            shiny::actionButton("btn_to_points", "进入点取值 \u2192",
              icon = shiny::icon("arrow-right"), width = "100%")
          ),
          shiny::mainPanel(
            width = 9,
            shiny::h4("样品图像预览"),
            shiny::div(class = "plot-container",
              shiny::plotOutput("sample_preview_plot", height = "200px",
                brush = shiny::brushOpts(id = "sample_preview_brush", resetOnNew = TRUE))
            ),
            shiny::p(shiny::em("提示：拖拽鼠标框选样品感兴趣区域，点击'应用裁剪'后计算pH。")),
            shiny::hr(),
            shiny::h4("pH 二维分布图"),
            shiny::div(class = "plot-container",
              shiny::plotOutput("pH_map_plot", height = "400px",
                brush = shiny::brushOpts(id = "pH_map_brush", resetOnNew = TRUE),
                click = "pH_map_click")
            ),
            shiny::p(shiny::em("提示：使用左侧按钮旋转、裁剪。拖拽鼠标框选区域进行裁剪。"))
          )
        )
      ),

      # ================================================================
      # TAB 4: Point Value Extraction (unchanged)
      # ================================================================
      shiny::tabPanel(
        title = shiny::span(shiny::span(class = "step-number", "4"), "点取值"),
        value = "tab_points",
        shiny::sidebarLayout(
          shiny::sidebarPanel(
            width = 3,
            shiny::h4("点取值操作"),
            shiny::p("在pH分布图上点击取点，值将实时显示在右侧表格中。"),
            shiny::numericInput("point_buffer_mm", "取值半径 (mm)",
              value = 1, min = 0.1, step = 0.1),
            shiny::hr(),
            shiny::actionButton("btn_clear_points", "清除所有点",
              icon = shiny::icon("trash"), width = "100%"),
            shiny::actionButton("btn_undo_point", "撤销上一个点",
              icon = shiny::icon("undo"), width = "100%"),
            shiny::hr(),
            shiny::downloadButton("btn_export_points", "导出点数据 (CSV)",
              class = "btn-success", style = "width:100%")
          ),
          shiny::mainPanel(
            width = 9,
            shiny::fluidRow(
              shiny::column(7,
                shiny::h4("pH分布图 — 点击取值"),
                shiny::div(class = "plot-container",
                  shiny::plotOutput("point_pick_plot", height = "500px",
                    click = "point_pick_click")
                )
              ),
              shiny::column(5,
                shiny::h4("取点值列表"),
                shiny::div(style = "max-height:500px; overflow-y:auto;",
                  shiny::tableOutput("point_values_table")
                ),
                shiny::h5(shiny::textOutput("point_count")),
                shiny::verbatimTextOutput("point_last_value")
              )
            )
          )
        )
      ),

      # ================================================================
      # TAB 5: Line Transect Extraction (unchanged)
      # ================================================================
      shiny::tabPanel(
        title = shiny::span(shiny::span(class = "step-number", "5"), "线取剖面"),
        value = "tab_line",
        shiny::sidebarLayout(
          shiny::sidebarPanel(
            width = 3,
            shiny::h4("线剖面操作"),
            shiny::p("在pH分布图上依次点击，连成折线。"),
            shiny::hr(),
            shiny::h5("采样参数"),
            shiny::uiOutput("actual_line_length_ui"),
            shiny::numericInput("line_interval", "采样间隔 (mm)",
              value = 0.1, min = 0.01, step = 0.05),
            shiny::numericInput("line_length", "总长度 (mm，不超过实际线段长度)",
              value = 30, min = 0.1, step = 1),
            shiny::hr(),
            shiny::h5("十字垂向剖面（点击选完折线剖面后再进行勾选，如遇bug可尝试撤销上一个顶点）"),
            shiny::checkboxInput("show_perpendicular", "\u663E\u793A\u5782\u76F4\u7EBF\u6BB5 (\u5341\u5B57\u67B6)", value = FALSE),
            shiny::fluidRow(
              shiny::column(6, shiny::numericInput("perp_spacing",
                "\u95F4\u8DDD (mm)", value = 5, min = 0.5, step = 1)),
              shiny::column(6, shiny::numericInput("perp_length",
                "\u957F\u5EA6 (mm)", value = 10, min = 1, step = 1))
            ),
            shiny::hr(),
            shiny::actionButton("btn_extract_line", "提取剖面值",
              icon = shiny::icon("chart-line"),
              class = "btn-primary", width = "100%"),
            shiny::hr(),
            shiny::actionButton("btn_clear_line", "清除折线",
              icon = shiny::icon("trash"), width = "100%"),
            shiny::actionButton("btn_undo_line_point", "撤销上一个顶点",
              icon = shiny::icon("undo"), width = "100%"),
            shiny::hr(),
            shiny::downloadButton("btn_export_line_data", "导出剖面数据 (CSV)",
              class = "btn-success", style = "width:100%")
          ),
          shiny::mainPanel(
            width = 9,
            shiny::fluidRow(
              shiny::column(6,
                shiny::h4("pH分布图 — 点击画折线"),
                shiny::div(class = "plot-container",
                  shiny::plotOutput("line_pick_plot", height = "520px",
                    click = "line_pick_click")
                ),
                shiny::p(shiny::em("红点：折线顶点；红线：主剖面；青色十字：垂向剖面"))
              ),
              shiny::column(6,
                shiny::h4("沿剖面的pH分布"),
                shiny::div(class = "plot-container",
                  shiny::plotOutput("line_profile_plot", height = "250px")
                ),
                shiny::h4("沿剖面垂直方向pH分布"),
                shiny::div(class = "plot-container",
                  shiny::plotOutput("perp_profile_plot", height = "270px")
                )
              )
            ),
            shiny::hr(),
            shiny::h4("剖面数据表"),
            shiny::div(style = "max-height:300px; overflow-y:auto;",
              shiny::tableOutput("line_profile_table")
            )
          )
        )
      ),

      # ================================================================
      # TAB 6: Help (unchanged)
      # ================================================================
      shiny::tabPanel(
        title = "帮助",
        value = "tab_help",
        shiny::fluidRow(
          shiny::column(8, offset = 2,
            shiny::h3("pHOptode v1.0 使用说明"),
            shiny::hr(),
            shiny::h4("工作流程"),
            shiny::tags$ol(
              shiny::tags$li(shiny::strong("图像加载与裁剪："),
                "上传校准曲线荧光图像（JPG/PNG/TIF），选择指示通道（通常Green=2）和参比通道（通常Red=3）。拖拽鼠标框选含校准点的有效区域并裁剪。设置分辨率：例如 1300像素 = 100mm。"),
              shiny::tags$li(shiny::strong("校准曲线："),
                "输入已知的pH梯度序列（逗号分隔或一行一个），生成校准表。在Ratio图上按pH从低到高依次点击对应的校准点，荧光强度值自动填入表中。完成后点击执行拟合获得Boltzmann sigmoid参数。"),
              shiny::tags$li(shiny::strong("样品pH制图："),
                "加载样品荧光图像（与校准图像使用相同通道配置的独立图像文件），可裁剪样品感兴趣区域。点击'计算pH分布图'使用Tab 2的校准参数计算全图pH。可旋转（0/90/180/270度）、裁剪、调整colorbar范围和颜色方案。可导出为GeoTIFF。"),
              shiny::tags$li(shiny::strong("点取值："),
                "在pH图上点击取点，实时显示pH值。可设置取值半径（mm）。数据可导出CSV。"),
              shiny::tags$li(shiny::strong("线取剖面："),
                "在pH图上依次点击形成折线，设置采样间隔和总长度。可勾选十字垂向剖面，在主剖面线的等距位置生成垂直短线（青色十字架），提取垂直方向上的pH分布曲线。数据可导出CSV。")
            ),
            shiny::hr(),
            shiny::h4("公式说明"),
            shiny::p("单Sigmoid (Boltzmann) 拟合："),
            shiny::p(shiny::em("y = m2 + (m1 - m2) / (1 + exp((pH - pKa) / b))")),
            shiny::p("pH反算公式："),
            shiny::p(shiny::em("pH = pKa + b * ln((m1 - R) / (R - m2))")),
            shiny::p("其中 R = 指示通道/参比通道 的比值。"),
            shiny::hr(),
            shiny::h4("引用"),
            shiny::p("孙曦 (Xi Sun) — 云南省农业科学院"),
            shiny::p("邮箱: sunxi_36@163.com"),
            shiny::p("Sun, X. (2026). pHOptode: Planar Optode pH Image Analysis Toolkit. R package version 1.0.0.")
          )
        )
      )
    )
  )
}
