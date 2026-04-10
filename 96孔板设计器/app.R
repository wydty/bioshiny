if (!require("pacman")) install.packages("pacman")
pacman::p_load(shiny, bslib, ggplot2, dplyr, DT, colourpicker, openxlsx, tidyr, officer, rvg, ggforce)

# 生成孔板坐标
generate_wells <- function(n_rows, n_cols) {
  rows <- LETTERS[1:n_rows]
  expand.grid(
    row = rows,
    col = 1:n_cols
  ) %>%
    dplyr::arrange(row, col) %>%
    dplyr::mutate(
      well = paste0(row, sprintf("%02d", col)),
      x = col,
      y = as.integer(factor(row, levels = rev(rows)))
    )
}

# 孔板规格
plate_specs <- list(
  "24孔" = list(rows = 4, cols = 6),
  "48孔" = list(rows = 6, cols = 8),
  "96孔" = list(rows = 8, cols = 12),
  "384孔" = list(rows = 16, cols = 24)
)

# 支持多种格式保存ggplot图形
choicesformat <- c(
  'pdf(图)' = 'pdf', 'PPTX(图)' = 'pptx', 'jpg(位图)' = 'jpg', 
  'png(位图)' = 'png', 'tiff(位图)' = 'tiff', 'svg(矢量)' = 'svg', 'bmp(位图)' = 'bmp'
)
vectorGraphicFormats <- c("pdf", "svg")
rasterGraphicFormats <- c("bmp", "jpg", "png", "tiff")
graphicFormats <- c(rasterGraphicFormats, vectorGraphicFormats)

ggsave2down2 <- function(
  filename = "ggplot2save2",
  plot = ggplot2::last_plot(),
  type = "pdf",
  scale = 1,
  width = par("din")[1],
  height = par("din")[2],
  units = c("in", "cm", "mm"),
  dpi = 300L,
  limitsize = FALSE,
  ...
) {
  if (!inherits(plot, "ggplot")) stop("plot should be a ggplot2 plot")
  if (!(type %in% graphicFormats)) stop(paste("Graphic type not supported. Choose from:", paste0(graphicFormats, collapse = ", ")))
  
  # 定义各种格式的设备函数
  ggeps <- ggps <- function(..., width, height) {
    grDevices::postscript(..., width = width, height = height, onefile = FALSE, horizontal = FALSE, paper = "special")
  }
  ggtex <- function(..., width, height) grDevices::pictex(..., width = width, height = height)
  ggpdf <- function(...) grDevices::cairo_pdf(...)
  ggsvg <- function(...) grDevices::svg(...)
  ggwmf <- function(..., width, height) grDevices::win.metafile(..., width = width, height = height)
  ggemf <- function(..., width, height) grDevices::win.metafile(..., width = width, height = height)
  ggpng <- function(..., width, height) grDevices::png(..., width = width, height = height, res = dpi, units = "in")
  ggjpg <- function(..., width, height) grDevices::jpeg(..., width = width, height = height, res = dpi, units = "in")
  ggbmp <- function(..., width, height) grDevices::bmp(..., width = width, height = height, res = dpi, units = "in")
  ggtiff <- function(..., width, height) grDevices::tiff(..., width = width, height = height, res = dpi, units = "in")
  
  units <- match.arg(units)
  convert_to_inches <- function(x, units) {
    x <- switch(units, `in` = x, cm = x / 2.54, mm = x / 2.54 / 10)
  }
  convert_from_inches <- function(x, units) {
    x <- switch(units, `in` = x, cm = x * 2.54, mm = x * 2.54 * 10)
  }
  
  if (!missing(width)) width <- convert_to_inches(width, units)
  if (!missing(height)) height <- convert_to_inches(height, units)
  
  width <- width * scale
  height <- height * scale
  
  if (limitsize && (width >= 50 || height >= 50)) {
    stop("Dimensions exceed 50 inches. If you are sure you want these dimensions, use 'limitsize=FALSE'.")
  }
  
  graphicDevice <- get(paste0("gg", type))
  graphicDevice(file = filename, width = width, height = height, ...)
  print(plot)
  grDevices::dev.off()
  invisible(NULL)
}

ui <- fluidPage(
  theme = bslib::bs_theme(bootswatch = "flatly"),
  titlePanel("多孔板交互式设计器"),
  fluidRow(
    column(3,
      wellPanel(
        bslib::accordion(
          bslib::accordion_panel(
            "板型选择",
            radioButtons("plate_type", "孔板规格",
              choices = names(plate_specs),
              selected = "96孔"
            ),
            open = TRUE
          ),
          bslib::accordion_panel(
            "分组管理",
            textInput("group_name", "分组名称", value = "Group 1"),
            colourInput("group_color", "分组颜色", value = "#3182bd"),
            fluidRow(
              column(6, actionButton("add_group", "添加分组", class = "btn-primary btn-block")),
              column(6, actionButton("update_group", "修改分组", class = "btn-warning btn-block"))
            ),
            hr(),
            selectInput("selected_group", "当前选中分组", choices = NULL, selected = NULL),
            fluidRow(
              column(6, actionButton("delete_group", "删除分组", class = "btn-danger btn-block")),
              column(6, actionButton("clear_group", "清除分组孔位", class = "btn-secondary btn-block"))
            ),
            hr(),
            actionButton("clear_all", "清空全部", class = "btn-danger btn-block"),
            open = TRUE
          ),

          bslib::accordion_panel(
            "下载",
            radioButtons("download_type", "下载内容",
              choices = c(
                "下载图形" = "plot",
                "下载数据" = "data"
              ),
              selected = "plot"),
            # 图形下载选项
            conditionalPanel(
              "input.download_type == 'plot'",
              selectInput("export_format", "图形格式",
                choices = c(
                  'PDF(矢量)' = 'pdf',
                  'SVG(矢量)' = 'svg',
                  'PNG(位图)' = 'png',
                  'JPG(位图)' = 'jpg',
                  'TIFF(位图)' = 'tiff',
                  'BMP(位图)' = 'bmp',
                  'PPTX(图)' = 'pptx'
                ),
                selected = "png"),
              numericInput("export_width", "图形宽度", value = 15, min = 5, max = 50, step = 1),
              fluidRow(
                column(6, selectInput("export_units", "单位",
                  choices = c("英寸" = "in", "厘米" = "cm", "毫米" = "mm"), selected = "cm")),
                column(6, numericInput("export_dpi", "DPI(位图)", value = 300, min = 72, max = 600, step = 30))
              ),
              helpText("高度自动按孔板比例计算，无需手动设置")
            ),
            open = FALSE
          ),
          bslib::accordion_panel(
            "使用说明",
            p("✓ 点击单个选择"),
            p("✓ 拖动鼠标框选多个"),
            p("1. 选择孔板规格（24/48/96/384孔）"),
            p("2. 输入分组名称和颜色，点击'添加分组'"),
            p("3. 选中分组后，点击或拖动框选分配孔位"),
            p("4. Excel导出包含多个sheet：汇总、宽格式矩阵"),
            open = FALSE
          )
        ),
        hr(),
        downloadButton("do_download", "开始下载", class = "btn-primary btn-block")
      )
    ),
    column(9,
      uiOutput("plot_container"),
      hr(),
      h4("分组汇总表"),
      DT::dataTableOutput("group_table"),
      br()
    )
  )
)

server <- function(input, output, session) {
  
  # 当前孔板数据
  current_wells <- reactive({
    spec <- plate_specs[[input$plate_type]]
    generate_wells(spec$rows, spec$cols)
  })
  
  # 分组数据
  groups <- reactiveVal(data.frame(
    group_id = integer(0),
    group_name = character(0),
    color = character(0),
    stringsAsFactors = FALSE
  ))
  
  # 孔位分配数据
  assignments <- reactiveVal(data.frame(
    well = character(0),
    group_id = integer(0),
    stringsAsFactors = FALSE
  ))
  
  # 下一个ID
  next_id <- reactiveVal(1)
  
  # 更新分组选择下拉框
  observe({
    g <- groups()
    if (nrow(g) > 0) {
      choices <- setNames(g$group_id, g$group_name)
      updateSelectInput(session, "selected_group", choices = choices)
    } else {
      updateSelectInput(session, "selected_group", choices = NULL)
    }
  })
  
  # 添加分组
  observeEvent(input$add_group, {
    if (input$group_name == "") {
      showModal(modalDialog(title = "错误", "分组名称不能为空", easyClose = TRUE))
      return()
    }
    g <- groups()
    # 检查名称是否已存在
    if (input$group_name %in% g$group_name) {
      showModal(modalDialog(title = "错误", "分组名称已存在，请使用其他名称", easyClose = TRUE))
      return()
    }
    new_row <- data.frame(
      group_id = next_id(),
      group_name = input$group_name,
      color = input$group_color,
      stringsAsFactors = FALSE
    )
    groups(rbind(g, new_row))
    next_id(next_id() + 1)
    # 添加成功后清空输入框，方便添加下一个分组
    updateTextInput(session, "group_name", value = "")
  })
  
  # 当选中分组改变时，自动更新输入框为当前分组的值
  observeEvent(input$selected_group, {
    if (is.null(input$selected_group) || input$selected_group == "") return()
    g <- groups()
    sel <- as.integer(input$selected_group)
    if (nrow(g[g$group_id == sel, ]) == 0) return()
    
    current <- g[g$group_id == sel, ]
    updateTextInput(session, "group_name", value = current$group_name)
    updateColourInput(session, "group_color", value = current$color)
  })
  
  # 更新分组
  observeEvent(input$update_group, {
    if (is.null(input$selected_group) || input$selected_group == "") {
      showModal(modalDialog(title = "错误", "请先选择一个分组", easyClose = TRUE))
      return()
    }
    if (input$group_name == "") {
      showModal(modalDialog(title = "错误", "分组名称不能为空", easyClose = TRUE))
      return()
    }
    g <- groups()
    sel <- as.integer(input$selected_group)
    if (nrow(g[g$group_id == sel, ]) == 0) return()
    
    # 检查名称是否与其他分组重复（排除自己）
    existing_names <- g$group_name[g$group_id != sel]
    if (input$group_name %in% existing_names) {
      showModal(modalDialog(title = "错误", "分组名称已存在，请使用其他名称", easyClose = TRUE))
      return()
    }
    
    g$group_name[g$group_id == sel] <- input$group_name
    g$color[g$group_id == sel] <- input$group_color
    groups(g)
  })
  
  # 删除分组
  observeEvent(input$delete_group, {
    if (is.null(input$selected_group) || input$selected_group == "") {
      showModal(modalDialog(title = "错误", "请先选择一个分组", easyClose = TRUE))
      return()
    }
    sel <- as.integer(input$selected_group)
    g <- groups()
    a <- assignments()
    
    groups(g[g$group_id != sel, ])
    assignments(a[a$group_id != sel, ])
  })
  
  # 清除分组孔位
  observeEvent(input$clear_group, {
    if (is.null(input$selected_group) || input$selected_group == "") {
      showModal(modalDialog(title = "错误", "请先选择一个分组", easyClose = TRUE))
      return()
    }
    sel <- as.integer(input$selected_group)
    a <- assignments()
    assignments(a[a$group_id != sel, ])
  })
  
  # 清空全部
  observeEvent(input$clear_all, {
    groups(data.frame(group_id = integer(0), group_name = character(0), color = character(0), stringsAsFactors = FALSE))
    assignments(data.frame(well = character(0), group_id = integer(0), stringsAsFactors = FALSE))
    next_id(1)
  })
  
  # 处理单个点击
  shiny::observeEvent(input$plot_click, {
    if (is.null(input$selected_group) || input$selected_group == "") {
      shiny::showModal(shiny::modalDialog(title = "错误", "请先选择一个分组", easyClose = TRUE))
      return()
    }
    
    click_x <- round(input$plot_click$x)
    click_y <- round(input$plot_click$y)
    
    # 找到点击的孔位
    clicked_well <- current_wells() %>% dplyr::filter(x == click_x, y == click_y) %>% dplyr::pull(well)
    
    if (length(clicked_well) == 0) return()
    
    a <- assignments()
    sel_group <- as.integer(input$selected_group)
    
    # 检查是否已经分配
    if (clicked_well %in% a$well) {
      # 如果已经分配给当前分组，则取消
      if (a$group_id[a$well == clicked_well] == sel_group) {
        a <- a[a$well != clicked_well, ]
        assignments(a)
      } else {
        # 分配给当前分组（覆盖）
        a <- a[a$well != clicked_well, ]
        a <- rbind(a, data.frame(well = clicked_well, group_id = sel_group, stringsAsFactors = FALSE))
        assignments(a)
      }
    } else {
      # 新分配
      a <- rbind(a, data.frame(well = clicked_well, group_id = sel_group, stringsAsFactors = FALSE))
      assignments(a)
    }
  })
  
  # 处理brush框选多个
  shiny::observeEvent(input$plot_brush, {
    if (is.null(input$selected_group) || input$selected_group == "") {
      shiny::showModal(shiny::modalDialog(title = "错误", "请先选择一个分组", easyClose = TRUE))
      return()
    }
    
    brush <- input$plot_brush
    if (is.null(brush)) return()
    
    # 找到框选范围内的所有孔位
    selected_wells <- current_wells() %>%
      dplyr::filter(x >= brush$xmin, x <= brush$xmax, y >= brush$ymin, y <= brush$ymax) %>%
      dplyr::pull(well)
    
    if (length(selected_wells) == 0) return()
    
    a <- assignments()
    sel_group <- as.integer(input$selected_group)
    
    # 移除这些孔位原来的分配，然后分配给当前分组
    a <- a[!a$well %in% selected_wells, ]
    new_assignments <- data.frame(well = selected_wells, group_id = sel_group, stringsAsFactors = FALSE)
    assignments(rbind(a, new_assignments))
  })
  
  # 计算图形尺寸（根据用户设置保持正确比例）
  plot_dimensions <- reactive({
    spec <- plate_specs[[input$plate_type]]
    n_rows <- spec$rows
    n_cols <- spec$cols
    
    # 根据用户设置导出尺寸计算像素高度
    # 这里我们保持和导出相同的宽高比（按孔板行列比例），以像素显示
    # 转换单位为英寸，然后按dpi转像素
    units <- input$export_units
    w_in <- switch(units, `in` = input$export_width, cm = input$export_width / 2.54, mm = input$export_width / 2.54 / 10)
    # 高度自动按孔板比例计算: 宽:高 = n_cols : n_rows → h_in = w_in * n_rows / n_cols
    h_in <- w_in * n_rows / n_cols
    
    # 96dpi 用于网页显示，限制最大高度不超过800像素
    height_pixels <- round(h_in * 96)
    max_height_pixels <- 800
    if (height_pixels > max_height_pixels) {
      # 等比例缩小
      scale <- max_height_pixels / height_pixels
      height_pixels <- max_height_pixels
      w_in <- w_in * scale
    }
    
    list(
      width_pixels = round(w_in * 96),
      height_pixels = height_pixels,
      w_in = w_in,
      h_in = h_in
    )
  })
  
  # 动态输出plotOutput，高度随用户设置变化
  output$plot_container <- shiny::renderUI({
    dims <- plot_dimensions()
    shiny::plotOutput(
      "plate_plot", 
      click = "plot_click", 
      brush = "plot_brush", 
      height = paste0(dims$height_pixels, "px")
    )
  })
  
  # 绘制孔板（圆形）
# 在server外面定义共用函数
# 生成孔板ggplot对象，供预览和下载共用
generate_plate_plot <- function(plot_data, plate_type) {
  spec <- plate_specs[[plate_type]]
  n_rows <- spec$rows
  n_cols <- spec$cols
  row_labels <- rev(LETTERS[1:n_rows])
  
  # 使用相对坐标：直径永远占单元格的 90%
  # 坐标空间里一个单元格 = 1 x 1 单位，所以直径 = 0.9
  # 在coord_equal()下，x和y单位相等，所以永远保持圆形
  diameter <- 0.9
  # 点大小转换：ggplot size 是 mm，但我们需要相对坐标比例
  # 更好方法：用ggforce::geom_circle用数据坐标绘制，比例永远正确
  # 添加circle半径列
  plot_data$.radius <- diameter / 2
  
  # 文字大小根据行数调整
  base_text_size <- ifelse(n_rows <= 8, 3.5, 2.2)
  base_axis_text_size <- ifelse(n_rows <= 8, 12, 8)
  
  ggplot2::ggplot() +
    # 背景方框
    ggplot2::geom_tile(data = plot_data, ggplot2::aes(x = x, y = y), fill = "#f8f8f8", color = "#cccccc", size = 0.3, width = 1, height = 1) +
    # 使用ggforce绘制绝对比例的圆（数据坐标，不管输出尺寸）
    ggforce::geom_circle(
      data = plot_data,
      ggplot2::aes(x0 = x, y0 = y, r = .radius),
      fill = "white", color = "#333333", size = 0.5
    ) +
    # 分组填充颜色
    ggforce::geom_circle(
      data = plot_data %>% dplyr::filter(!is.na(group_id)),
      ggplot2::aes(x0 = x, y0 = y, r = .radius, fill = color),
      color = "#333333", size = 0.5
    ) +
    # 孔位名称文字
    ggplot2::geom_text(data = plot_data, ggplot2::aes(x = x, y = y, label = well), size = base_text_size) +
    ggplot2::scale_fill_identity() +
    ggplot2::scale_x_continuous(limits = c(0.5, n_cols + 0.5), breaks = 1:n_cols) +
    ggplot2::scale_y_continuous(limits = c(0.5, n_rows + 0.5), breaks = 1:n_rows, labels = row_labels) +
    ggplot2::coord_equal() +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      panel.grid = ggplot2::element_blank(),
      axis.text = ggplot2::element_text(size = base_axis_text_size, face = "bold"),
      axis.title = ggplot2::element_blank(),
      plot.margin = grid::unit(c(1, 1, 1, 1), "cm")
    )
}

  # 绘制孔板（圆形）
  output$plate_plot <- shiny::renderPlot({
    g <- groups()
    a <- assignments()
    wells_data <- current_wells()
    
    plot_data <- wells_data %>%
      dplyr::left_join(a, by = "well") %>%
      dplyr::left_join(g, by = "group_id")
    
    generate_plate_plot(
      plot_data = plot_data,
      plate_type = input$plate_type
    )
  })
  
  # 分组汇总表
  output$group_table <- DT::renderDataTable({
    g <- groups()
    a <- assignments()
    
    if (nrow(g) == 0) {
      return(data.frame())
    }
    
    # 使用dplyr统计，避免table转换为因子问题
    a_count <- a %>%
      dplyr::group_by(group_id) %>%
      dplyr::summarise(count = dplyr::n(), .groups = "drop") %>%
      dplyr::ungroup() %>%
      as.data.frame()
    
    summary_df <- g %>%
      dplyr::left_join(a_count, by = "group_id") %>%
      dplyr::mutate(count = ifelse(is.na(count), 0, count)) %>%
      dplyr::select(分组ID = group_id, 分组名称 = group_name, 颜色 = color, 孔位数 = count)
    
    # 给颜色列添加背景色 - 使用JS回调根据颜色值设置背景，同时保持文字显示
    DT::datatable(summary_df, options = list(
      pageLength = 10, 
      dom = "tip",
      rowCallback = DT::JS(
        "function(row, data) {",
        "  var color = data[2];",
        "  $('td:eq(2)', row).css('background-color', color);",
        "  // 根据背景亮度选择文字颜色（保证可读性）",
        "  var r = parseInt(color.slice(1, 3), 16);",
        "  var g = parseInt(color.slice(3, 5), 16);",
        "  var b = parseInt(color.slice(5, 7), 16);",
        "  var brightness = (r * 299 + g * 587 + b * 114) / 1000;",
        "  var textColor = brightness > 128 ? 'black' : 'white';",
        "  $('td:eq(2)', row).css('color', textColor);",
        "}"
      )
    ), rownames = FALSE)
  })
  
  # 统一处理下载 - 图形或数据
  output$do_download <- downloadHandler(
    filename = function() {
      if (input$download_type == "plot") {
        paste0(gsub("孔", "", input$plate_type), "-plate.", input$export_format)
      } else {
        paste0(gsub("孔", "", input$plate_type), "-plate-assignment.xlsx")
      }
    },
    content = function(file) {
      if (input$download_type == "plot") {
        # ---------------- 下载图形 ----------------
        g <- groups()
        a <- assignments()
        wells_data <- current_wells()
        
        plot_data <- wells_data %>%
          dplyr::left_join(a, by = "well") %>%
          dplyr::left_join(g, by = "group_id")
        
        p <- generate_plate_plot(
          plot_data = plot_data,
          plate_type = input$plate_type
        )
        
        # 自动计算高度
        spec <- plate_specs[[input$plate_type]]
        n_rows <- spec$rows
        n_cols <- spec$cols
        export_height <- input$export_width * n_rows / n_cols
        
        # 处理PPTX格式
        if (input$export_format == "pptx") {
          # 创建PPT并插入可编辑矢量图形
          doc <- officer::read_pptx()
          doc <- officer::add_slide(doc, layout = "Title and Content", master = "Office Theme")
          # 将ggplot转为可编辑矢量图形
          p_dml <- rvg::dml(ggobj = p)
          doc <- officer::ph_with(doc, value = p_dml, location = officer::ph_location_fullsize())
          print(doc, target = file)
        } else {
          # 使用自定义函数保存其他图形格式
          ggsave2down2(
            filename = file,
            plot = p,
            type = input$export_format,
            width = input$export_width,
            height = export_height,
            units = input$export_units,
            dpi = input$export_dpi,
            limitsize = FALSE
          )
        }
      } else {
        # ---------------- 下载数据 ----------------
        g <- groups()
        a <- assignments()
        wells_data <- current_wells()
        spec <- plate_specs[[input$plate_type]]
        
        # Sheet 1: 明细列表
        sheet1_data <- wells_data %>%
          dplyr::left_join(a, by = "well") %>%
          dplyr::left_join(g, by = "group_id") %>%
          dplyr::select(well, row, col, group_name, group_id, color) %>%
          dplyr::arrange(row, col) %>%
          dplyr::rename(
            孔位 = well,
            行 = row,
            列 = col,
            分组名称 = group_name,
            分组ID = group_id,
            分组颜色 = color
          )
        
        # Sheet 2: 宽格式矩阵（分组名称）
        wide_matrix <- wells_data %>%
          dplyr::left_join(a, by = "well") %>%
          dplyr::left_join(g, by = "group_id") %>%
          dplyr::select(row, col, group_name) %>%
          tidyr::pivot_wider(names_from = col, values_from = group_name) %>%
          as.data.frame()
        rownames(wide_matrix) <- wide_matrix$row
        wide_matrix <- wide_matrix[, -1, drop = FALSE]
        colnames(wide_matrix) <- paste0("列", colnames(wide_matrix))
        
        # 创建workbook
        wb <- openxlsx::createWorkbook()
        
        # Sheet 1: 明细
        openxlsx::addWorksheet(wb, "明细列表")
        openxlsx::writeData(wb, "明细列表", sheet1_data, startRow = 1, startCol = 1)
        
        # Sheet 2: 宽格式矩阵
        # 不转置，保持行=孔板行(A-H)，列=孔板列(1-12)，和实际孔板布局一致
        openxlsx::addWorksheet(wb, "宽格式矩阵")
        openxlsx::writeData(wb, "宽格式矩阵", wide_matrix, colNames = TRUE, rowNames = TRUE)
        
        # 给宽格式矩阵添加背景色
        if (nrow(a) > 0) {
          # 为每个已分配的单元格添加背景色
          for (i in 1:nrow(wells_data)) {
            well_row <- wells_data$row[i]
            well_col <- wells_data$col[i]
            well_name <- wells_data$well[i]
            
            idx <- which(a$well == well_name)
            if (length(idx) > 0) {
              gid <- a$group_id[idx]
              color <- g$color[g$group_id == gid]
              if (length(color) > 0) {
                # Excel坐标: 行名占1列，列名占1行，所以：
                # excel_row = 行号在rownames中的位置 + 1（因为标题行占第1行）
                # excel_col = 列号 + 1（因为行名列占第1列）
                excel_row <- which(rownames(wide_matrix) == well_row) + 1
                excel_col <- well_col + 1
                fillStyle <- openxlsx::createStyle(fgFill = color)
                openxlsx::addStyle(wb, "宽格式矩阵", fillStyle, rows = excel_row, cols = excel_col, gridExpand = FALSE)
              }
            }
          }
        }
        
        # Sheet 3: 分组汇总
        a_count <- a %>%
          dplyr::group_by(group_id) %>%
          dplyr::summarise(count = dplyr::n(), .groups = "drop") %>%
          dplyr::ungroup() %>%
          as.data.frame()
        
        summary_df <- g %>%
          dplyr::left_join(a_count, by = "group_id") %>%
          dplyr::mutate(count = ifelse(is.na(count), 0, count)) %>%
          dplyr::select(分组ID = group_id, 分组名称 = group_name, 颜色 = color, 孔位数 = count)
        
        openxlsx::addWorksheet(wb, "分组汇总")
        openxlsx::writeData(wb, "分组汇总", summary_df, startRow = 1, startCol = 1)
        
        openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
      }
    }
  )
}

shiny::shinyApp(ui, server)
