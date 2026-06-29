# ===========================================================================
# pHOptode - Shiny Server Logic
# Author: Xi Sun, Yunnan Academy of Agricultural Sciences (sunxi_36@163.com)
# ===========================================================================

#' @export
pHOptode_server <- function(input, output, session) {

  # =========================================================================
  # Reactive Values
  # =========================================================================

  # -- Image data --
  loaded_image <- shiny::reactiveVal(NULL)     # original image (RasterStack)
  display_image <- shiny::reactiveVal(NULL)    # displayed version (after crop)
  ratio_raster <- shiny::reactiveVal(NULL)     # Indicator/Reference ratio
  indicator_band_val <- shiny::reactiveVal(2)
  reference_band_val <- shiny::reactiveVal(3)
  resolution_mm_per_px <- shiny::reactiveVal(120/4296)
  image_cropped <- shiny::reactiveVal(FALSE)    # flag: has been cropped?

  # -- Calibration --
  cal_pH_seq <- shiny::reactiveVal(NULL)        # vector of known pH values
  cal_data <- shiny::reactiveVal(NULL)          # data.frame: pH_known, indicator, reference, ratio
  cal_click_idx <- shiny::reactiveVal(1)         # which row to fill next
  cal_last_click <- shiny::reactiveVal(NULL)
  nls_fit <- shiny::reactiveVal(NULL)
  fit_done <- shiny::reactiveVal(FALSE)

  # -- pH map --
  pH_raster <- shiny::reactiveVal(NULL)
  pH_raster_display <- shiny::reactiveVal(NULL)
  rotation_angle <- shiny::reactiveVal(0)
  crop_extent <- shiny::reactiveVal(NULL)

  # -- Point picking --
  picked_points <- shiny::reactiveVal(data.frame(
    id = character(), x = numeric(), y = numeric(),
    pH_value = numeric(), stringsAsFactors = FALSE
  ))

  # -- Line transect --
  line_vertices <- shiny::reactiveVal(data.frame(
    x = numeric(), y = numeric(), stringsAsFactors = FALSE
  ))
  line_profile_data <- shiny::reactiveVal(NULL)
  perp_profile_data   <- shiny::reactiveVal(NULL)   # perpendicular cross-section data

  # Reactive: actual polyline length in mm (computed from vertices + resolution)
  actual_line_length_mm <- shiny::reactive({
    verts <- line_vertices()
    if (nrow(verts) < 2) return(NA_real_)
    res_val <- resolution_mm_per_px()
    total_px <- 0
    for (i in 2:nrow(verts)) {
      dx <- verts$x[i] - verts$x[i - 1]
      dy <- verts$y[i] - verts$y[i - 1]
      total_px <- total_px + sqrt(dx^2 + dy^2)
    }
    round(total_px * res_val, 2)
  })

  # -- Sample image (Tab 3) --
  sample_image <- shiny::reactiveVal(NULL)           # raw sample RasterStack
  sample_display_image <- shiny::reactiveVal(NULL)   # after optional crop in Tab 3
  sample_ratio_raster <- shiny::reactiveVal(NULL)    # ratio from sample image
  sample_cropped_tab3 <- shiny::reactiveVal(FALSE)   # flag: sample image cropped?
  calibration_confirmed <- shiny::reactiveVal(FALSE) # Tab 2 calibration done?

  # -- Status --
  setup_confirmed <- shiny::reactiveVal(FALSE)

  # =========================================================================
  # TAB 1: Image Loading, Channel Selection, Resolution, and Cropping
  # =========================================================================

  # Load image
  shiny::observeEvent(input$image_file, {
    shiny::req(input$image_file)
    fpath <- input$image_file$datapath
    tryCatch({
      img <- raster::stack(fpath)
      loaded_image(img)
      display_image(img)
      image_cropped(FALSE)

      n_bands <- raster::nlayers(img)
      if (n_bands >= 3) {
        shiny::updateSelectInput(session, "indicator_band", selected = 2)
        shiny::updateSelectInput(session, "reference_band", selected = 3)
      } else if (n_bands == 2) {
        shiny::updateSelectInput(session, "indicator_band", selected = 2)
        shiny::updateSelectInput(session, "reference_band", selected = 1)
      }

      shiny::showNotification(
        sprintf("图像加载成功: %d 波段, %d x %d 像素",
                n_bands, ncol(img), nrow(img)),
        type = "message", duration = 3)
    }, error = function(e) {
      shiny::showNotification(paste("图像加载失败:", e$message),
                              type = "error", duration = 5)
    })
  })

  # Resolution display
  output$resolution_display <- shiny::renderText({
    if (input$known_pixels > 0 && input$known_mm > 0) {
      res <- input$known_mm / input$known_pixels
      sprintf("分辨率: %.4f mm/pixel\n像素大小: %.1f \u00B5m/pixel",
              res, res * 1000)
    } else "请输入有效的像素数和距离"
  })

  # Image info
  output$image_info <- shiny::renderText({
    img <- display_image()
    if (is.null(img)) return("未加载图像")
    crop_tag <- if (image_cropped()) " [已裁剪]" else ""
    sprintf("文件名: %s%s\n波段数: %d\n宽度: %d px\n高度: %d px\n实际宽度: %.1f mm\n实际高度: %.1f mm",
      input$image_file$name, crop_tag,
      raster::nlayers(img), ncol(img), nrow(img),
      ncol(img) * (input$known_mm / input$known_pixels),
      nrow(img) * (input$known_mm / input$known_pixels)
    )
  })

  # Main preview plot (with brush for cropping)
  output$preview_plot <- shiny::renderPlot({
    img <- display_image()
    if (is.null(img)) {
      plot(0, 0, type = "n", axes = FALSE, xlab = "", ylab = "",
           main = "请加载图像文件")
      text(0, 0, "无图像")
      return()
    }
    if (raster::nlayers(img) >= 3) {
      raster::plotRGB(img, 1, 2, 3, stretch = "lin")
    } else {
      raster::plot(img[[1]], main = "波段 1")
    }
    if (image_cropped()) {
      graphics::mtext("已裁剪", side = 3, line = -1, cex = 1.2,
                      col = "red", font = 2)
    }
  })

  # Apply crop from brush
  shiny::observeEvent(input$btn_apply_crop, {
    brush <- input$preview_brush
    img <- display_image()
    if (is.null(brush) || is.null(img)) {
      shiny::showNotification("请先在主图上拖拽矩形选框！", type = "warning")
      return()
    }
    tryCatch({
      cropped <- crop_raster(img,
        brush$xmin, brush$xmax, brush$ymin, brush$ymax)
      display_image(cropped)
      image_cropped(TRUE)
      shiny::showNotification("校准曲线图像裁剪完成！", type = "message", duration = 2)
    }, error = function(e) {
      shiny::showNotification(paste("裁剪失败:", e$message), type = "error")
    })
  })

  # Reset crop
  shiny::observeEvent(input$btn_reset_crop_tab1, {
    orig <- loaded_image()
    if (!is.null(orig)) {
      display_image(orig)
      image_cropped(FALSE)
      shiny::showNotification("裁剪已重置！", type = "message", duration = 2)
    }
  })

  # Preview indicator
  output$preview_indicator <- shiny::renderPlot({
    img <- display_image()
    if (is.null(img)) return()
    ib <- as.integer(input$indicator_band)
    if (ib <= raster::nlayers(img)) {
      raster::plot(img[[ib]], main = paste("指示通道 (Band", ib, ")"),
                   col = gray.colors(100, start = 0, end = 1))
    }
  })

  # Preview reference
  output$preview_reference <- shiny::renderPlot({
    img <- display_image()
    if (is.null(img)) return()
    rb <- as.integer(input$reference_band)
    if (rb <= raster::nlayers(img)) {
      raster::plot(img[[rb]], main = paste("参比通道 (Band", rb, ")"),
                   col = gray.colors(100, start = 0, end = 1))
    }
  })

  # Preview ratio
  output$preview_ratio <- shiny::renderPlot({
    img <- display_image()
    if (is.null(img)) return()
    ib <- as.integer(input$indicator_band)
    rb <- as.integer(input$reference_band)
    if (ib > raster::nlayers(img) || rb > raster::nlayers(img)) return()
    ratio <- img[[ib]] / img[[rb]]
    raster::plot(ratio, main = "Ratio (指示/参比)", col = rainbow(100))
  })

  # Confirm setup -> compute ratio and go to calibration
  shiny::observeEvent(input$btn_confirm_setup, {
    img <- display_image()
    if (is.null(img)) {
      shiny::showNotification("请先加载图像文件！", type = "error")
      return()
    }
    ib <- as.integer(input$indicator_band)
    rb <- as.integer(input$reference_band)
    if (ib > raster::nlayers(img) || rb > raster::nlayers(img)) {
      shiny::showNotification("通道选择无效！", type = "error")
      return()
    }

    ratio <- img[[ib]] / img[[rb]]
    ratio_raster(ratio)

    if (input$known_pixels > 0 && input$known_mm > 0) {
      resolution_mm_per_px(input$known_mm / input$known_pixels)
    }
    indicator_band_val(ib)
    reference_band_val(rb)
    setup_confirmed(TRUE)

    shiny::updateTabsetPanel(session, "main_tabs", selected = "tab_calibration")
    shiny::showNotification(
      sprintf("设置确认！分辨率: %.4f mm/pixel", resolution_mm_per_px()),
      type = "message", duration = 5)
  })

  # =========================================================================
  # TAB 2: Calibration (table-based pH input → click to fill → fit)
  # =========================================================================

  output$fit_done <- shiny::reactive({ fit_done() })
  shiny::outputOptions(output, "fit_done", suspendWhenHidden = FALSE)

  # Generate calibration data table from pH text input
  shiny::observeEvent(input$btn_gen_cal_table, {
    raw <- input$cal_pH_input
    if (is.null(raw) || nchar(trimws(raw)) == 0) {
      shiny::showNotification("请先输入pH值序列！", type = "warning")
      return()
    }

    # Parse: accept comma, newline, space, semicolon separators
    vals <- strsplit(gsub("[,\n; \t]+", ",", trimws(raw)), ",")[[1]]
    vals <- suppressWarnings(as.numeric(vals))
    vals <- vals[!is.na(vals)]

    if (length(vals) < 3) {
      shiny::showNotification("至少需要3个pH值！", type = "error")
      return()
    }

    cal_pH_seq(vals)
    cal_click_idx(1)
    cal_last_click(NULL)
    nls_fit(NULL)
    fit_done(FALSE)

    # Create empty data table
    cal_data(data.frame(
      pH_known   = vals,
      indicator  = rep(NA_real_, length(vals)),
      reference  = rep(NA_real_, length(vals)),
      ratio      = rep(NA_real_, length(vals)),
      stringsAsFactors = FALSE
    ))

    shiny::showNotification(
      sprintf("校准表已生成：%d 个pH梯度点。请在右侧图像上依次点击。", length(vals)),
      type = "message", duration = 5)
  })

  # Reset calibration table
  shiny::observeEvent(input$btn_reset_cal_table, {
    cal_data(NULL)
    cal_pH_seq(NULL)
    cal_click_idx(1)
    cal_last_click(NULL)
    nls_fit(NULL)
    fit_done(FALSE)
  })

  # Cal progress indicator
  output$cal_progress <- shiny::renderText({
    idx <- cal_click_idx()
    seqv <- cal_pH_seq()
    if (is.null(seqv)) return("请先生成校准表")
    total <- length(seqv)
    if (idx > total) {
      sprintf("已完成！%d / %d 个点", total, total)
    } else {
      sprintf("第 %d / %d 个点 (pH = %.2f)", idx, total, seqv[idx])
    }
  })

  # Track click on ratio image
  shiny::observeEvent(input$cal_ratio_click, {
    cal_last_click(list(x = input$cal_ratio_click$x, y = input$cal_ratio_click$y))
  })

  # Main calibration ratio plot
  output$cal_ratio_plot <- shiny::renderPlot({
    rat <- ratio_raster()
    if (is.null(rat)) {
      plot(0, 0, type = "n", axes = FALSE, main = "请先在Tab 1加载图像并确认设置")
      return()
    }

    raster::plot(rat, main = "Ratio 图像 — 按pH从低到高依次点击校准点",
                 col = rev(rainbow(100, start = 0, end = 4/6)))

    # Draw filled calibration points (already clicked)
    data <- cal_data()
    if (!is.null(data) && nrow(data) > 0) {
      filled <- which(!is.na(data$ratio))
      if (length(filled) > 0) {
        graphics::points(data$x[filled], data$y[filled],
                         pch = 21, bg = "green2", cex = 1.8,
                         col = "darkgreen")
        graphics::text(data$x[filled], data$y[filled],
                       labels = filled, pos = 3, offset = 0.8,
                       cex = 0.9, col = "darkgreen")
      }
    }

    # Show last click position
    lc <- cal_last_click()
    if (!is.null(lc)) {
      graphics::points(lc$x, lc$y, pch = 4, cex = 2, col = "blue", lwd = 2)
    }

    # Show current fill index hint
    idx <- cal_click_idx()
    seqv <- cal_pH_seq()
    if (!is.null(seqv) && idx <= length(seqv)) {
      graphics::mtext(sprintf("\u2190 点击第 %d 个点 (pH=%.2f)",
                              idx, seqv[idx]),
                      side = 1, line = -1, adj = 0, cex = 0.9, col = "blue")
    }
  })

  # ---- Auto-fill: on each click, fill the next row ----
  shiny::observeEvent(input$cal_ratio_click, {
    # This observer handles the actual data extraction and table filling
    lc <- cal_last_click()
    if (is.null(lc)) return()

    data <- cal_data()
    seqv <- cal_pH_seq()
    idx  <- cal_click_idx()
    rat  <- ratio_raster()
    img  <- display_image()

    if (is.null(data) || is.null(seqv) || is.null(rat) || is.null(img)) return()
    if (idx > nrow(data)) return()  # all filled

    ib <- as.integer(input$indicator_band)
    rb <- as.integer(input$reference_band)
    res_val <- resolution_mm_per_px()
    buffer_px <- input$cal_buffer_mm / res_val

    # Extract values with buffer
    ratio_val <- tryCatch({
      vals <- raster::extract(rat, cbind(lc$x, lc$y),
                              method = 'simple', buffer = buffer_px)
      if (length(vals) > 0 && length(vals[[1]]) > 0) {
        mean(vals[[1]], na.rm = TRUE)
      } else {
        raster::extract(rat, cbind(lc$x, lc$y))
      }
    }, error = function(e) NA)

    ind_val <- tryCatch({
      vals <- raster::extract(img[[ib]], cbind(lc$x, lc$y),
                              method = 'simple', buffer = buffer_px)
      if (length(vals) > 0 && length(vals[[1]]) > 0) {
        mean(vals[[1]], na.rm = TRUE)
      } else {
        raster::extract(img[[ib]], cbind(lc$x, lc$y))
      }
    }, error = function(e) NA)

    ref_val <- tryCatch({
      vals <- raster::extract(img[[rb]], cbind(lc$x, lc$y),
                              method = 'simple', buffer = buffer_px)
      if (length(vals) > 0 && length(vals[[1]]) > 0) {
        mean(vals[[1]], na.rm = TRUE)
      } else {
        raster::extract(img[[rb]], cbind(lc$x, lc$y))
      }
    }, error = function(e) NA)

    # Fill the current row
    data$x[idx]        <- lc$x
    data$y[idx]        <- lc$y
    data$indicator[idx] <- ind_val
    data$reference[idx] <- ref_val
    data$ratio[idx]     <- ratio_val
    cal_data(data)

    # Advance to next row
    new_idx <- idx + 1
    cal_click_idx(new_idx)

    # Notification
    if (new_idx > nrow(data)) {
      shiny::showNotification(
        sprintf("所有 %d 个点已完成！请点击'执行拟合'。", nrow(data)),
        type = "message", duration = 5)
    } else {
      shiny::showNotification(
        sprintf("点 #%d 已记录: ratio=%.3f → 请点击第 %d 个点 (pH=%.2f)",
                idx, ratio_val, new_idx, seqv[new_idx]),
        type = "message", duration = 3)
    }
  })

  # Undo last click
  shiny::observeEvent(input$btn_undo_cal_click, {
    data <- cal_data()
    idx  <- cal_click_idx()
    if (is.null(data)) return()
    if (idx <= 1) {
      shiny::showNotification("没有可撤销的点！", type = "warning")
      return()
    }
    # Clear the previous row
    prev_idx <- idx - 1
    data$indicator[prev_idx] <- NA_real_
    data$reference[prev_idx] <- NA_real_
    data$ratio[prev_idx]     <- NA_real_
    data$x[prev_idx]         <- NA_real_
    data$y[prev_idx]         <- NA_real_
    cal_data(data)
    cal_click_idx(prev_idx)
    nls_fit(NULL)
    fit_done(FALSE)
    shiny::showNotification(
      sprintf("已撤销点 #%d", prev_idx), type = "message", duration = 2)
  })

  # Calibration data table display
  output$cal_data_table <- shiny::renderTable({
    data <- cal_data()
    if (is.null(data)) {
      return(data.frame(提示 = "请先输入pH序列并点击'生成校准表'"))
    }
    # Show only columns user needs to see
    df <- data[, c("pH_known", "indicator", "reference", "ratio")]
    df
  }, digits = c(2, 2, 2, 4), rownames = FALSE)

  # Table status HTML
  output$cal_table_status <- shiny::renderText({
    data <- cal_data()
    idx  <- cal_click_idx()
    if (is.null(data)) return("")
    filled <- sum(!is.na(data$ratio))
    total  <- nrow(data)
    if (idx > total) {
      sprintf("<span style='color:green;font-weight:bold'>\u2713 已完成！%d/%d 个点已采值，可以执行拟合。</span>",
              filled, total)
    } else {
      sprintf("<span style='color:orange'>已采: %d/%d | 点击图像取第 %d 个点</span>",
              filled, total, idx)
    }
  })

  # ---- Sigmoid Fitting ----
  shiny::observeEvent(input$btn_fit, {
    data <- cal_data()
    if (is.null(data)) {
      shiny::showNotification("请先生成校准表！", type = "error")
      return()
    }
    # Use only filled rows
    complete <- which(!is.na(data$ratio))
    if (length(complete) < 4) {
      shiny::showNotification(
        sprintf("至少需要4个已采值的校准点！当前只有 %d 个。", length(complete)),
        type = "error")
      return()
    }

    # Sort by pH
    sub <- data[complete, ]
    sub <- sub[order(sub$pH_known), ]

    tryCatch({
      if (input$fit_model == "single") {
        fit <- fit_sigmoid_single(sub$pH_known, sub$ratio)
      } else {
        fit <- fit_sigmoid_double(sub$pH_known, sub$ratio)
      }
      nls_fit(fit)
      fit_done(TRUE)

      r2 <- calc_r_squared(fit)
      shiny::showNotification(
        sprintf("拟合成功！R\u00B2 = %.4f", r2["R_squared"]),
        type = "message", duration = 5)
    }, error = function(e) {
      shiny::showNotification(
        paste("拟合失败:", e$message),
        type = "error", duration = 8)
    })
  })

  # Fit summary
  output$fit_summary <- shiny::renderText({
    fit <- nls_fit()
    if (is.null(fit)) return("尚未拟合")
    r2 <- calc_r_squared(fit)
    cf <- stats::coef(fit)
    lines <- c("=== 拟合参数 ===")
    for (nm in names(cf)) {
      lines <- c(lines, sprintf("%s = %.6f", nm, cf[nm]))
    }
    lines <- c(lines, sprintf("\nR\u00B2 = %.6f", r2["R_squared"]))
    lines <- c(lines, sprintf("R\u00B2_adj = %.6f", r2["R_squared_adj"]))
    paste(lines, collapse = "\n")
  })

  # Calibration parameter table
  output$cal_params_table <- shiny::renderTable({
    fit <- nls_fit()
    if (is.null(fit)) return(NULL)
    get_calibration_params(fit)
  }, digits = 6, rownames = FALSE)

  # Calibration fit plot (with dynamic range markers)
  output$cal_fit_plot <- shiny::renderPlot({
    data <- cal_data()
    fit  <- nls_fit()

    if (is.null(data)) {
      plot(0, 0, type = "n", axes = FALSE, main = "等待校准数据")
      return()
    }
    complete <- which(!is.na(data$ratio))
    if (length(complete) == 0) {
      plot(0, 0, type = "n", axes = FALSE, main = "请点击图像取点")
      return()
    }

    sub <- data[complete, ]
    sub <- sub[order(sub$pH_known), ]

    graphics::plot(sub$pH_known, sub$ratio,
         pch = 19, col = "blue4", cex = 1.5,
         xlab = "pH", ylab = "Ratio (指示/参比)",
         main = "校准曲线")

    if (!is.null(fit)) {
      pH_seq <- seq(min(sub$pH_known) - 0.5, max(sub$pH_known) + 0.5,
                    length.out = 200)
      pred <- stats::predict(fit, newdata = data.frame(x = pH_seq))
      graphics::lines(pH_seq, pred, col = "red", lwd = 2)

      r2 <- calc_r_squared(fit)

      # -- Dynamic range markers (only for single sigmoid) --
      dr_legend <- c(sprintf("R\u00B2 = %.4f", r2["R_squared"]),
                     sprintf("R\u00B2_adj = %.4f", r2["R_squared_adj"]))
      dr_cols   <- c("black", "black")
      dr_lty    <- c(NA, NA)
      dr_pch    <- c(NA, NA)
      dr_lwd    <- c(NA, NA)

      if (input$fit_model == "single") {
        tryCatch({
          dr <- calc_dynamic_range(fit, range_type = input$dynamic_range_type)
          y_range <- graphics::par("usr")[3:4]
          # Shaded region between pH_low and pH_high
          graphics::rect(dr$pH_low, y_range[1], dr$pH_high, y_range[2],
                         col = grDevices::adjustcolor("steelblue", alpha.f = 0.12),
                         border = NA)
          # Vertical dashed lines
          graphics::abline(v = dr$pH_low,  col = "steelblue", lty = 2, lwd = 1.8)
          graphics::abline(v = dr$pH_high, col = "steelblue", lty = 2, lwd = 1.8)
          # Labels at top
          y_top <- y_range[2] - (y_range[2] - y_range[1]) * 0.05
          graphics::text(dr$pH_low,  y_top,
                         labels = sprintf("%.2f", dr$pH_low),
                         pos = 4, col = "steelblue", cex = 0.8, font = 2)
          graphics::text(dr$pH_high, y_top,
                         labels = sprintf("%.2f", dr$pH_high),
                         pos = 2, col = "steelblue", cex = 0.8, font = 2)
          dr_legend <- c(dr_legend,
                         sprintf("%s 动态范围", dr$range_label),
                         sprintf("\u0394pH = %.2f (%.2f ~ %.2f)",
                                 dr$delta_pH, dr$pH_low, dr$pH_high))
          dr_cols <- c(dr_cols, "steelblue", "steelblue")
          dr_lty  <- c(dr_lty, 2, NA)
          dr_lwd  <- c(dr_lwd, 1.8, NA)
          dr_pch  <- c(dr_pch, NA, NA)
        }, error = function(e) NULL)
      }

      graphics::legend("topright",
             legend = dr_legend,
             col    = dr_cols,
             lty    = dr_lty,
             lwd    = dr_lwd,
             pch    = dr_pch,
             bty = "n", cex = 0.85)
    }
  })

  # Dynamic range info panel
  output$dynamic_range_info <- shiny::renderUI({
    fit <- nls_fit()
    if (is.null(fit)) return(NULL)
    if (input$fit_model != "single") {
      return(shiny::p(style = "color:#888; margin:0;",
                      "动态范围仅适用于单 Sigmoid 模型"))
    }
    tryCatch({
      dr <- calc_dynamic_range(fit, range_type = input$dynamic_range_type)
      shiny::HTML(sprintf(
        "<table style='width:100%%;font-size:13px;border-collapse:collapse;'>
          <tr><td style='padding:2px 8px;'><b>范围定义</b></td>
              <td>%s 归一化响应</td></tr>
          <tr><td style='padding:2px 8px;'><b>pH 下限</b></td>
              <td>%.3f</td></tr>
          <tr><td style='padding:2px 8px;'><b>pH 上限</b></td>
              <td>%.3f</td></tr>
          <tr style='background:#e8f4fd;'>
              <td style='padding:2px 8px;'><b>&Delta;pH（动态范围）</b></td>
              <td><span style='color:#c0392b;font-weight:bold;font-size:15px'>%.3f</span></td></tr>
          <tr><td style='padding:2px 8px;'><b>pKa（拐点）</b></td>
              <td>%.3f</td></tr>
          <tr><td style='padding:2px 8px;'><b>|b|（敏感度）</b></td>
              <td>%.4f</td></tr>
        </table>",
        dr$range_label,
        dr$pH_low, dr$pH_high,
        dr$delta_pH,
        dr$pKa,
        abs(dr$b)
      ))
    }, error = function(e) {
      shiny::p(style = "color:red;",
               paste("计算失败:", e$message))
    })
  })

  # Confirm calibration -> set flag and go to Tab 3
  shiny::observeEvent(input$btn_confirm_cal, {
    fit <- nls_fit()
    if (is.null(fit)) {
      shiny::showNotification("请先完成校准拟合！", type = "error")
      return()
    }
    calibration_confirmed(TRUE)
    shiny::updateTabsetPanel(session, "main_tabs", selected = "tab_pHmap")
    shiny::showNotification(
      "校准已确认！请在 Tab 3 加载样品图像并计算 pH 分布图。",
      type = "message", duration = 5)
  })

  # =========================================================================
  # TAB 3: Sample pH Distribution Map
  # =========================================================================

  # Display channel config from Tab 1
  output$tab3_channel_info <- shiny::renderText({
    ib <- indicator_band_val()
    rb <- reference_band_val()
    sprintf("指示=Band%d, 参比=Band%d", ib, rb)
  })

  output$tab3_resolution_info <- shiny::renderText({
    res <- resolution_mm_per_px()
    sprintf("%.4f mm/pixel (%.1f \u00B5m/pixel)", res, res * 1000)
  })

  # Load sample image
  shiny::observeEvent(input$sample_image_file, {
    shiny::req(input$sample_image_file)
    fpath <- input$sample_image_file$datapath
    tryCatch({
      img <- raster::stack(fpath)
      sample_image(img)
      sample_display_image(img)
      sample_cropped_tab3(FALSE)
      sample_ratio_raster(NULL)
      # Clear previous pH if any
      pH_raster(NULL)
      pH_raster_display(NULL)
      rotation_angle(0)
      crop_extent(NULL)

      shiny::showNotification(
        sprintf("样品图像加载成功: %d 波段, %d x %d 像素",
                raster::nlayers(img), ncol(img), nrow(img)),
        type = "message", duration = 3)
    }, error = function(e) {
      shiny::showNotification(paste("样品图像加载失败:", e$message),
                              type = "error", duration = 5)
    })
  })

  # Sample image preview
  output$sample_preview_plot <- shiny::renderPlot({
    img <- sample_display_image()
    if (is.null(img)) {
      plot(0, 0, type = "n", axes = FALSE, xlab = "", ylab = "",
           main = "请加载样品荧光图像")
      text(0, 0, "无图像")
      return()
    }
    if (raster::nlayers(img) >= 3) {
      raster::plotRGB(img, 1, 2, 3, stretch = "lin")
    } else {
      raster::plot(img[[1]], main = "波段 1")
    }
    if (sample_cropped_tab3()) {
      graphics::mtext("已裁剪", side = 3, line = -1, cex = 1.2,
                      col = "red", font = 2)
    }
  })

  # Apply crop to sample image
  shiny::observeEvent(input$btn_sample_crop_apply, {
    brush <- input$sample_preview_brush
    img <- sample_display_image()
    if (is.null(brush) || is.null(img)) {
      shiny::showNotification("请先在样品预览图上拖拽矩形选框！", type = "warning")
      return()
    }
    tryCatch({
      cropped <- crop_raster(img,
        brush$xmin, brush$xmax, brush$ymin, brush$ymax)
      sample_display_image(cropped)
      sample_cropped_tab3(TRUE)
      sample_ratio_raster(NULL)
      shiny::showNotification("样品图像裁剪完成！", type = "message", duration = 2)
    }, error = function(e) {
      shiny::showNotification(paste("裁剪失败:", e$message), type = "error")
    })
  })

  # Reset sample crop
  shiny::observeEvent(input$btn_sample_crop_reset, {
    orig <- sample_image()
    if (!is.null(orig)) {
      sample_display_image(orig)
      sample_cropped_tab3(FALSE)
      sample_ratio_raster(NULL)
      shiny::showNotification("样品裁剪已重置！", type = "message", duration = 2)
    }
  })

  # Compute pH distribution map from sample image
  shiny::observeEvent(input$btn_compute_pH, {
    fit  <- nls_fit()
    img  <- sample_display_image()

    if (is.null(fit)) {
      shiny::showNotification("请先在 Tab 2 完成校准拟合！", type = "error")
      return()
    }
    if (is.null(img)) {
      shiny::showNotification("请先加载样品荧光图像！", type = "error")
      return()
    }

    ib <- indicator_band_val()
    rb <- reference_band_val()
    if (ib > raster::nlayers(img) || rb > raster::nlayers(img)) {
      shiny::showNotification(
        sprintf("样品图像波段不足（需要Band%d和Band%d，当前仅%d个波段）",
                ib, rb, raster::nlayers(img)),
        type = "error")
      return()
    }

    tryCatch({
      # Compute ratio from sample image
      sample_ratio <- img[[ib]] / img[[rb]]
      sample_ratio_raster(sample_ratio)

      # Compute pH using calibration fit
      pH <- pH.predict(sample_ratio, fit)
      pH_raster(pH)
      pH_raster_display(pH)
      rotation_angle(0)
      crop_extent(NULL)

      shiny::showNotification(
        sprintf("pH分布图计算完成！%d x %d 像素", ncol(pH), nrow(pH)),
        type = "message", duration = 5)
    }, error = function(e) {
      shiny::showNotification(
        paste("pH计算失败:", e$message),
        type = "error", duration = 8)
    })
  })

  output$pH_map_plot <- shiny::renderPlot({
    rast <- pH_raster_display()
    if (is.null(rast)) {
      plot(0, 0, type = "n", axes = FALSE, main = "请先加载样品图像并点击'计算pH分布图'")
      return()
    }
    pal_name <- COLOR_PALETTES[[input$cb_palette]]
    if (is.null(pal_name)) pal_name <- "viridis"
    cols <- get_palette(pal_name, input$cb_ncolors)
    if (input$cb_reverse) cols <- rev(cols)
    breaks <- seq(input$cb_min, input$cb_max, length.out = length(cols) + 1)
    raster::plot(rast, col = cols, breaks = breaks, zlim = c(input$cb_min, input$cb_max),
                 main = sprintf("pH分布图 (旋转: %d\u00B0)", rotation_angle()),
                 xlab = "像素", ylab = "像素")
  })

  # Rotation
  shiny::observeEvent(input$btn_rotate_0, {
    rotation_angle(0); pH_raster_display(pH_raster()); crop_extent(NULL)
  })
  shiny::observeEvent(input$btn_rotate_90, {
    rotation_angle(90); pH_raster_display(rotate_raster(pH_raster(), 90)); crop_extent(NULL)
  })
  shiny::observeEvent(input$btn_rotate_180, {
    rotation_angle(180); pH_raster_display(rotate_raster(pH_raster(), 180)); crop_extent(NULL)
  })
  shiny::observeEvent(input$btn_rotate_270, {
    rotation_angle(270); pH_raster_display(rotate_raster(pH_raster(), 270)); crop_extent(NULL)
  })

  # Crop pH map
  shiny::observeEvent(input$btn_crop, {
    brush <- input$pH_map_brush
    rast <- pH_raster_display()
    if (is.null(brush) || is.null(rast)) {
      shiny::showNotification("请先在图上拖拽矩形选框！", type = "warning")
      return()
    }
    tryCatch({
      cropped <- crop_raster(rast, brush$xmin, brush$xmax, brush$ymin, brush$ymax)
      pH_raster_display(cropped)
      crop_extent(list(xmin = brush$xmin, xmax = brush$xmax, ymin = brush$ymin, ymax = brush$ymax))
      shiny::showNotification("裁剪完成！", type = "message", duration = 2)
    }, error = function(e) {
      shiny::showNotification(paste("裁剪失败:", e$message), type = "error")
    })
  })

  shiny::observeEvent(input$btn_reset_crop, {
    crop_extent(NULL)
    ang <- rotation_angle()
    if (ang == 0) pH_raster_display(pH_raster())
    else pH_raster_display(rotate_raster(pH_raster(), ang))
    shiny::showNotification("裁剪已重置！", type = "message", duration = 2)
  })

  # Export GeoTIFF
  shiny::observeEvent(input$btn_export_map, {
    rast <- pH_raster_display()
    if (is.null(rast)) return()
    fname <- sprintf("pH_map_%s.tif", format(Sys.time(), "%Y%m%d_%H%M%S"))
    tryCatch({
      raster::writeRaster(rast, fname, format = "GTiff", overwrite = TRUE)
      shiny::showNotification(sprintf("已导出: %s", fname), type = "message", duration = 5)
    }, error = function(e) {
      shiny::showNotification(paste("导出失败:", e$message), type = "error")
    })
  })

  shiny::observeEvent(input$btn_to_points, {
    shiny::updateTabsetPanel(session, "main_tabs", selected = "tab_points")
  })

  # =========================================================================
  # TAB 4: Point Value Extraction
  # =========================================================================

  output$point_pick_plot <- shiny::renderPlot({
    rast <- pH_raster_display()
    if (is.null(rast)) {
      plot(0, 0, type = "n", axes = FALSE, main = "请先在Tab 3中准备pH分布图")
      return()
    }
    pal_name <- COLOR_PALETTES[[input$cb_palette]]
    if (is.null(pal_name)) pal_name <- "viridis"
    cols <- get_palette(pal_name, input$cb_ncolors)
    if (input$cb_reverse) cols <- rev(cols)
    breaks <- seq(input$cb_min, input$cb_max, length.out = length(cols) + 1)
    raster::plot(rast, col = cols, breaks = breaks, zlim = c(input$cb_min, input$cb_max),
                 main = "点击取pH值", xlab = "像素", ylab = "像素")
    pts <- picked_points()
    if (nrow(pts) > 0) {
      graphics::text(pts$x, pts$y, labels = sprintf("%.2f", pts$pH_value),
                     pos = 4, offset = 0.5, cex = 0.7, col = "red")
      graphics::points(pts$x, pts$y, pch = 21, bg = "red", cex = 1.2, col = "darkred")
    }
  })

  shiny::observeEvent(input$point_pick_click, {
    rast <- pH_raster_display()
    if (is.null(rast)) return()
    cx <- input$point_pick_click$x
    cy <- input$point_pick_click$y
    res_val <- resolution_mm_per_px()
    buffer_px <- input$point_buffer_mm / res_val
    val <- tryCatch({
      vals <- raster::extract(rast, cbind(cx, cy), buffer = buffer_px)
      if (length(vals) > 0 && length(vals[[1]]) > 0) mean(vals[[1]], na.rm = TRUE)
      else raster::extract(rast, cbind(cx, cy))
    }, error = function(e) NA)
    pts <- picked_points()
    new_row <- data.frame(id = as.character(nrow(pts) + 1), x = cx, y = cy,
                          pH_value = val, stringsAsFactors = FALSE)
    picked_points(rbind(pts, new_row))
  })

  output$point_values_table <- shiny::renderTable({
    pts <- picked_points()
    if (nrow(pts) == 0) return(data.frame(提示 = "请在左侧pH图上点击取值"))
    pts
  }, digits = c(0, 1, 1, 2), rownames = FALSE)

  output$point_count <- shiny::renderText({
    sprintf("已取 %d 个点", nrow(picked_points()))
  })

  output$point_last_value <- shiny::renderText({
    pts <- picked_points()
    if (nrow(pts) == 0) return("")
    last <- pts[nrow(pts), ]
    sprintf("最新点: pH = %.3f  (x=%.1f, y=%.1f)", last$pH_value, last$x, last$y)
  })

  shiny::observeEvent(input$btn_clear_points, {
    picked_points(data.frame(id = character(), x = numeric(), y = numeric(),
                             pH_value = numeric(), stringsAsFactors = FALSE))
  })

  shiny::observeEvent(input$btn_undo_point, {
    pts <- picked_points()
    if (nrow(pts) > 0) picked_points(pts[-nrow(pts), ])
  })

  output$btn_export_points <- shiny::downloadHandler(
    filename = function() sprintf("pH_points_%s.csv", format(Sys.time(), "%Y%m%d_%H%M%S")),
    content = function(file) {
      utils::write.csv(picked_points(), file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )

  # =========================================================================
  # TAB 5: Line Transect Extraction
  # =========================================================================

  # Actual polyline length display in Tab 5 sidebar
  output$actual_line_length_ui <- shiny::renderUI({
    act_mm <- actual_line_length_mm()
    if (is.na(act_mm)) {
      shiny::p(shiny::em("实际线段长度: —（请画线）"),
               style = "color:#888; font-size:12px; margin-bottom:4px;")
    } else {
      shiny::div(
        style = "background:#e8f4fd; border:1px solid #3498db; border-radius:4px; padding:6px 10px; margin-bottom:6px;",
        shiny::strong(sprintf("\U1F4CF 实际线段长度: %.2f mm", act_mm)),
        shiny::p(sprintf("总长度 (下方输入) 不能超过 %.2f mm", act_mm),
                 style = "margin:0; font-size:11px; color:#555;")
      )
    }
  })

  output$line_pick_plot <- shiny::renderPlot({
    rast <- pH_raster_display()
    if (is.null(rast)) {
      plot(0, 0, type = "n", axes = FALSE, main = "请先在Tab 3中准备pH分布图")
      return()
    }
    pal_name <- COLOR_PALETTES[[input$cb_palette]]
    if (is.null(pal_name)) pal_name <- "viridis"
    cols <- get_palette(pal_name, input$cb_ncolors)
    if (input$cb_reverse) cols <- rev(cols)
    breaks <- seq(input$cb_min, input$cb_max, length.out = length(cols) + 1)
    act_mm <- actual_line_length_mm()
    main_title <- if (!is.na(act_mm)) {
      sprintf("点击绘制折线  （实际长度: %.2f mm）", act_mm)
    } else {
      "点击绘制折线"
    }
    raster::plot(rast, col = cols, breaks = breaks, zlim = c(input$cb_min, input$cb_max),
                 main = main_title, xlab = "像素", ylab = "像素")
    verts <- line_vertices()
    if (nrow(verts) >= 1) {
      graphics::points(verts$x, verts$y, pch = 19, col = "red", cex = 1.5)
      graphics::text(verts$x, verts$y, labels = 1:nrow(verts), pos = 3,
                     offset = 0.5, cex = 0.8, col = "red3")
    }
    if (nrow(verts) >= 2) {
      # Draw the polyline
      graphics::lines(verts$x, verts$y, col = "red", lwd = 2.5)

      # ---- Ruler annotation along the polyline ----
      res_val <- resolution_mm_per_px()
      nv <- nrow(verts)

      # Cumulative pixel distance along polyline
      cum_dist_px <- numeric(nv)
      for (i in 2:nv) {
        seg_dx <- verts$x[i] - verts$x[i - 1]
        seg_dy <- verts$y[i] - verts$y[i - 1]
        seg_len <- sqrt(seg_dx^2 + seg_dy^2)
        cum_dist_px[i] <- cum_dist_px[i - 1] + seg_len
      }
      total_dist_mm <- cum_dist_px[nv] * res_val

      # Auto-scale tick interval based on total length
      if (total_dist_mm <= 10) {
        tick_interval_mm <- 1;   label_every <- 5
      } else if (total_dist_mm <= 25) {
        tick_interval_mm <- 2;   label_every <- 5
      } else if (total_dist_mm <= 60) {
        tick_interval_mm <- 5;   label_every <- 2
      } else if (total_dist_mm <= 150) {
        tick_interval_mm <- 10;  label_every <- 2
      } else {
        tick_interval_mm <- 20;  label_every <- 2
      }

      tick_positions_mm <- seq(0, total_dist_mm, by = tick_interval_mm)

      for (tk_i in seq_along(tick_positions_mm)) {
        tick_mm <- tick_positions_mm[tk_i]
        tick_px <- tick_mm / res_val

        # Find segment containing this distance
        seg_idx <- which(cum_dist_px >= tick_px)[1]
        if (is.na(seg_idx)) seg_idx <- nv     # clamp to last segment end
        if (seg_idx < 2)    seg_idx <- 2

        # Interpolate x,y along the segment
        seg_start <- cum_dist_px[seg_idx - 1]
        seg_end   <- cum_dist_px[seg_idx]
        seg_len   <- seg_end - seg_start
        t <- if (seg_len > 1e-9) (tick_px - seg_start) / seg_len else 0.5
        t <- max(0, min(1, t))

        px <- verts$x[seg_idx - 1] + t * (verts$x[seg_idx] - verts$x[seg_idx - 1])
        py <- verts$y[seg_idx - 1] + t * (verts$y[seg_idx] - verts$y[seg_idx - 1])

        # Segment direction vector
        dx <- verts$x[seg_idx] - verts$x[seg_idx - 1]
        dy <- verts$y[seg_idx] - verts$y[seg_idx - 1]
        dir_len <- sqrt(dx^2 + dy^2)
        if (dir_len < 1e-9) next

        # Perpendicular unit vector
        perp_x <- -dy / dir_len
        perp_y <-  dx / dir_len

        # Tick lengths (in plot units = pixels)
        is_major <- ((tk_i - 1) %% label_every == 0)
        major_len <- max(3, min(ncol(rast), nrow(rast)) * 0.015)
        minor_len <- major_len * 0.55

        tick_len <- if (is_major) major_len else minor_len
        line_wd  <- if (is_major) 2.0 else 1.0
        tick_col <- if (is_major) "darkblue" else "steelblue"

        # Draw tick crossing the line
        graphics::segments(
          px - perp_x * tick_len, py - perp_y * tick_len,
          px + perp_x * tick_len, py + perp_y * tick_len,
          col = tick_col, lwd = line_wd
        )

        # Label major ticks (offset slightly along perpendicular)
        if (is_major) {
          label_offset <- max(4, major_len * 1.1)
          graphics::text(
            px + perp_x * label_offset, py + perp_y * label_offset,
            labels = sprintf("%.0f", tick_mm),
            cex = 0.7, col = "darkblue", font = 2
          )
        }
      }

      # Show tick interval info (length already shown in title)
      graphics::mtext(
        sprintf("刻度间隔: %d mm", tick_interval_mm),
        side = 3, line = -1, adj = 0, cex = 0.8, col = "darkblue")
    }

    # ---- Draw perpendicular cross-section lines (十字架) ----
    if (isTRUE(input$show_perpendicular) && nrow(verts) >= 2) {
      spacing_mm   <- input$perp_spacing
      perp_len_mm  <- input$perp_length
      half_len_px  <- (perp_len_mm / 2) / res_val

      # Determine perpendicular positions along the polyline
      if (total_dist_mm < spacing_mm) {
        perp_positions <- total_dist_mm / 2
      } else {
        perp_positions <- seq(spacing_mm, total_dist_mm - spacing_mm, by = spacing_mm)
        if (length(perp_positions) == 0) perp_positions <- total_dist_mm / 2
      }

      for (pos_mm in perp_positions) {
        pos_px <- pos_mm / res_val

        # Find which segment this position falls on
        seg_idx <- which(cum_dist_px >= pos_px)[1]
        if (is.na(seg_idx)) seg_idx <- nv
        if (seg_idx < 2)    seg_idx <- 2

        # Interpolate center point
        seg_start <- cum_dist_px[seg_idx - 1]
        seg_end   <- cum_dist_px[seg_idx]
        seg_len   <- seg_end - seg_start
        t <- if (seg_len > 1e-9) (pos_px - seg_start) / seg_len else 0.5
        t <- max(0, min(1, t))
        cx <- verts$x[seg_idx - 1] + t * (verts$x[seg_idx] - verts$x[seg_idx - 1])
        cy <- verts$y[seg_idx - 1] + t * (verts$y[seg_idx] - verts$y[seg_idx - 1])

        # Tangent direction
        dx <- verts$x[seg_idx] - verts$x[seg_idx - 1]
        dy <- verts$y[seg_idx] - verts$y[seg_idx - 1]
        dir_len <- sqrt(dx^2 + dy^2)
        if (dir_len < 1e-9) next

        # Perpendicular unit vector
        perp_x <- -dy / dir_len
        perp_y <-  dx / dir_len

        # Draw perpendicular segment (cyan / 青色)
        graphics::segments(
          cx - perp_x * half_len_px, cy - perp_y * half_len_px,
          cx + perp_x * half_len_px, cy + perp_y * half_len_px,
          col = "#00bcd4", lwd = 2.0
        )

        # Draw center dot at intersection
        graphics::points(cx, cy, pch = 3, col = "#00bcd4", cex = 0.9, lwd = 1.5)
      }
    }
  })

  shiny::observeEvent(input$line_pick_click, {
    cx <- input$line_pick_click$x
    cy <- input$line_pick_click$y
    verts <- line_vertices()
    line_vertices(rbind(verts, data.frame(x = cx, y = cy, stringsAsFactors = FALSE)))
    # After adding a point, update line_length max to actual length
    shiny::isolate({
      act_mm <- actual_line_length_mm()
      if (!is.na(act_mm)) {
        cur_val <- input$line_length
        shiny::updateNumericInput(session, "line_length",
          max = act_mm,
          value = min(cur_val, act_mm))
      }
    })
  })

  shiny::observeEvent(input$btn_clear_line, {
    line_vertices(data.frame(x = numeric(), y = numeric(), stringsAsFactors = FALSE))
    line_profile_data(NULL)
    perp_profile_data(NULL)
    shiny::updateNumericInput(session, "line_length", max = Inf, value = 30)
  })

  shiny::observeEvent(input$btn_undo_line_point, {
    verts <- line_vertices()
    if (nrow(verts) > 0) line_vertices(verts[-nrow(verts), ])
    # Recompute actual length after undo
    shiny::isolate({
      act_mm <- actual_line_length_mm()
      if (!is.na(act_mm)) {
        shiny::updateNumericInput(session, "line_length",
          max = act_mm,
          value = min(input$line_length, act_mm))
      } else {
        shiny::updateNumericInput(session, "line_length", max = Inf)
      }
    })
  })

  shiny::observeEvent(input$btn_extract_line, {
    rast  <- pH_raster_display()
    verts <- line_vertices()
    if (is.null(rast)) {
      shiny::showNotification("没有pH分布图！", type = "error"); return()
    }
    if (nrow(verts) < 2) {
      shiny::showNotification("至少需要2个顶点！", type = "error"); return()
    }
    tryCatch({
      res_val <- resolution_mm_per_px()
      line <- sf::st_linestring(as.matrix(verts)) |> sf::st_sfc()
      profile <- pick_values_along_line(rast, line,
        interval = input$line_interval,
        length   = input$line_length,
        res      = res_val)
      line_profile_data(profile)
      actual_used_mm <- max(profile$distance_mm, na.rm = TRUE)

      # Perpendicular cross-section extraction
      if (isTRUE(input$show_perpendicular)) {
        perp_data <- pick_values_perpendicular(
          rast, verts,
          spacing_mm     = input$perp_spacing,
          perp_length_mm = input$perp_length,
          interval_mm    = input$line_interval,
          res            = res_val)
        perp_profile_data(perp_data)
        n_perp <- if (!is.null(perp_data)) length(unique(perp_data$pos_along)) else 0
        shiny::showNotification(
          sprintf("提取完成！主剖面共 %d 个采样点 (%.2f mm)；垂向 %d 个十字剖面",
                  nrow(profile), actual_used_mm, n_perp),
          type = "message", duration = 5)
      } else {
        perp_profile_data(NULL)
        shiny::showNotification(
          sprintf("提取完成！共 %d 个采样点，覆盖 %.2f mm",
                  nrow(profile), actual_used_mm),
          type = "message", duration = 4)
      }
    }, error = function(e) {
      shiny::showNotification(paste("提取失败:", e$message), type = "error", duration = 8)
    })
  })

  output$line_profile_plot <- shiny::renderPlot({
    prof <- line_profile_data()
    if (is.null(prof)) {
      plot(0, 0, type = "n", axes = FALSE, main = "请画线后点击'提取剖面值'")
      return()
    }
    ggplot2::ggplot(prof, ggplot2::aes(x = distance_mm, y = value)) +
      ggplot2::geom_point(color = "red3", size = 1.5, alpha = 0.7) +
      ggplot2::geom_line(color = "steelblue", linewidth = 0.8) +
      ggplot2::labs(x = "距起点的距离 (mm)", y = "pH", title = "沿剖面pH分布") +
      ggplot2::theme_bw(base_size = 13) +
      ggplot2::theme(panel.grid.minor = ggplot2::element_blank(),
                     plot.title = ggplot2::element_text(face = "bold"))
  })

  output$perp_profile_plot <- shiny::renderPlot({
    pdata <- perp_profile_data()
    if (is.null(pdata) || nrow(pdata) == 0) {
      plot(0, 0, type = "n", axes = FALSE,
           main = "\u52FE\u9009\u201C\u663E\u793A\u5782\u76F4\u7EBF\u6BB5\u201D\u540E\u63D0\u53D6\u5256\u9762\u503C")
      return()
    }
    # Remove NA pH values
    pdata <- pdata[!is.na(pdata$pH), , drop = FALSE]
    if (nrow(pdata) == 0) {
      plot(0, 0, type = "n", axes = FALSE,
           main = "\u5782\u76F4\u65B9\u5411\u65E0\u6709\u6548\u6570\u636E")
      return()
    }
    # Create label for each position along main transect
    pdata$pos_label <- sprintf("%.0f mm", pdata$pos_along)
    # Order positions for legend
    pdata$pos_label <- factor(pdata$pos_label,
      levels = unique(pdata$pos_label[order(pdata$pos_along)]))

    n_positions <- length(unique(pdata$pos_along))
    # Use a color scale appropriate for number of lines
    ggplot2::ggplot(pdata,
      ggplot2::aes(x = perp_dist, y = pH,
                   color = pos_label, group = pos_along)) +
      ggplot2::geom_line(linewidth = 1.0) +
      ggplot2::geom_point(size = 1.2, alpha = 0.7) +
      ggplot2::scale_color_viridis_d(
        name = "\u4E3B\u5256\u9762\u4F4D\u7F6E",
        option = if (n_positions <= 8) "D" else "H") +
      ggplot2::labs(
        x = "\u5782\u76F4\u4E8E\u4E3B\u5256\u9762\u7684\u8DDD\u79BB (mm)",
        y = "pH",
        title = "\u6CBF\u5256\u9762\u5782\u76F4\u65B9\u5411pH\u5206\u5E03") +
      ggplot2::theme_bw(base_size = 12) +
      ggplot2::theme(
        panel.grid.minor = ggplot2::element_blank(),
        plot.title = ggplot2::element_text(face = "bold"),
        legend.title = ggplot2::element_text(size = 10),
        legend.text  = ggplot2::element_text(size = 8))
  })

  output$line_profile_table <- shiny::renderTable({
    prof <- line_profile_data()
    if (is.null(prof)) return(data.frame(提示 = "请画线后点击'提取剖面值'"))
    if (nrow(prof) > 200) prof <- prof[seq(1, nrow(prof), length.out = 200), ]
    prof
  }, digits = c(1, 3), rownames = FALSE)

  output$btn_export_line_data <- shiny::downloadHandler(
    filename = function() sprintf("pH_line_profile_%s.csv", format(Sys.time(), "%Y%m%d_%H%M%S")),
    content = function(file) {
      prof <- line_profile_data()
      if (!is.null(prof)) {
        utils::write.csv(prof, file, row.names = FALSE, fileEncoding = "UTF-8")
      }
    }
  )
}
