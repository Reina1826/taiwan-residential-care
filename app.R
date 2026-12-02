# Load package.
library(shiny)
library(ggplot2)
library(tidyr)
library(bslib)

# Read data.
q1 <- read.csv("data/Q1_summary.csv")
q2 <- read.csv("data/Q2_county_summary_2024.csv")
q3_region <- read.csv("data/Q3_region_type_summary_2024.csv")
q3_type <- read.csv("data/Q3_type_summary_2024.csv")


# Common settings.

# Use default font for WebR.
plot_font_family <- "sans"

# Use HTML select.
# Prevent password manager popup.
safeSelectInput <- function(...) {
  shiny::selectInput(
    ...,
    selectize = FALSE
  )
}


# RWD

# Set chart min width.
plot_min_width <- 640

# Shared chart container.
responsivePlotOutput <- function(
    outputId,
    height = "400px",
    min_width = plot_min_width
) {
  div(
    class = "responsive-plot-container",
    
    # Hint for mobile users.
    div(
      class = "plot-scroll-hint",
      "← 可左右滑動查看完整圖表 →"
    ),
    
    # Allow horizontal scroll.
    div(
      class = "plot-scroll-wrapper",
      tabindex = "0",
      role = "region",
      `aria-label` = "可橫向捲動的資料圖表",
      
      # Keep chart min width.
      div(
        class = "plot-scroll-content",
        
        style = paste0(
          "min-width: ",
          min_width,
          "px;"
        ),
        
        # Use imageOutput instead of plotOutput.
        shiny::imageOutput(
          outputId = outputId,
          width = "100%",
          height = height,
          fill = FALSE
        )
      )
    )
  )
}

# RWD CSS.
responsive_css <- "
  .responsive-plot-container {
    display: block;
    width: 100%;
    max-width: 100%;
    min-width: 0;
  }

  .plot-scroll-wrapper {
    display: block;
    width: 100%;
    max-width: 100%;
    min-width: 0;
    overflow-x: auto;
    overflow-y: hidden;
    -webkit-overflow-scrolling: touch;
    overscroll-behavior-x: contain;
    scrollbar-width: thin;
  }

  .plot-scroll-content {
    display: block;
    width: 100%;
  }

  .plot-scroll-content .shiny-image-output {
    display: block;
    width: 100% !important;
    min-width: 640px;
  }

  .plot-scroll-content .shiny-image-output img {
    display: block;
    width: 100% !important;
    min-width: 640px;
    max-width: none !important;
    height: auto !important;
  }

  .card,
  .card-body {
    min-width: 0;
  }

  .plot-scroll-hint {
    display: none;
    color: #795744;
    font-size: 0.85rem;
    text-align: center;
    margin-bottom: 8px;
  }

  @media (max-width: 767px) {
    .plot-scroll-hint {
      display: block;
    }
  }
"


# Cairo settings.

# Use Cairo PNG instead of renderPlot.
# Fix chart display problem on Safari / WebKit.
# Shared function for all charts.
renderCairoPlot <- function(
    session,
    outputId,
    plot_func,
    height = 400
) {
  
  # Evaluate arguments first.
  force(session)
  force(outputId)
  force(plot_func)
  force(height)
  
  shiny::renderImage({
    
    # Get chart width from browser.
    width <- session$clientData[[
      paste0("output_", outputId, "_width")
    ]]
    
    req(
      is.numeric(width),
      is.finite(width),
      width > 0
    )
    
    # Min width is 640px.
    # Resize chart on desktop.
    width <- max(
      plot_min_width,
      round(width)
    )
    
    # Get chart height.
    image_height <- if (is.function(height)) {
      height()
    } else {
      height
    }
    
    image_height <- round(image_height)
    
    req(
      is.finite(image_height),
      image_height > 0
    )
    
    # Create ggplot.
    p <- plot_func()
    
    # Create temp PNG file.
    path <- tempfile(
      pattern = paste0(outputId, "-"),
      fileext = ".png"
    )
    
    # Use built-in Cairo.
    # No extra package needed.
    tryCatch({
      
      grDevices::png(
        filename = path,
        width = width,
        height = image_height,
        units = "px",
        type = "cairo",
        res = 96,
        bg = "white"
      )
      
      # Draw chart and close device.
      tryCatch({
        
        print(p)
        
      }, finally = {
        
        grDevices::dev.off()
        
      })
      
      # Return PNG to Shiny.
      list(
        src = path,
        contentType = "image/png",
        width = width,
        height = image_height,
        alt = outputId
      )
      
    }, error = function(e) {
      
      # Delete temp file if error.
      unlink(path)
      stop(e)
      
    })
    
    # Delete temp file after output.
  }, deleteFile = TRUE)
}


# Q1 data.

# Only keep 4 regions.
q1_region <- subset(q1, Region != "Taiwan total")

# Get Taiwan total data.
q1_total <- subset(q1, Region == "Taiwan total")

# Set region order.
q1_region$Region <- factor(
  q1_region$Region,
  levels = c("North", "Central", "South", "East")
)

# Change wide data to long data.
q1_people <- pivot_longer(
  q1_region,
  cols = c(Capacity, Residents),
  names_to = "Metric",
  values_to = "People"
)


# Q2 data.

# Remove county without rate (Lienchiang).
q2_valid <- subset(q2, !is.na(Rate))

# Chinese county names.
county_labels <- c(
  "Taipei City" = "臺北市",
  "New Taipei City" = "新北市",
  "Keelung City" = "基隆市",
  "Taoyuan City" = "桃園市",
  "Hsinchu City" = "新竹市",
  "Hsinchu County" = "新竹縣",
  "Miaoli County" = "苗栗縣",
  "Taichung City" = "臺中市",
  "Changhua County" = "彰化縣",
  "Nantou County" = "南投縣",
  "Yunlin County" = "雲林縣",
  "Chiayi City" = "嘉義市",
  "Chiayi County" = "嘉義縣",
  "Tainan City" = "臺南市",
  "Kaohsiung City" = "高雄市",
  "Pingtung County" = "屏東縣",
  "Yilan County" = "宜蘭縣",
  "Hualien County" = "花蓮縣",
  "Taitung County" = "臺東縣",
  "Penghu County" = "澎湖縣",
  "Kinmen County" = "金門縣",
  "Lienchiang County" = "連江縣"
)

# Choices for county select.
# Chinese in UI, English in chart.
county_choices <- setNames(
  q2_valid$County,
  county_labels[q2_valid$County]
)

# Set county colors.
county_colors <- c(
  "A" = "#2A6C96",
  "B" = "#4B9F93",
  "Other" = "#9BA3AE"
)


# Q3 data.

# Chinese facility type names.
type_labels <- c(
  "Long-term care" = "長期照護型",
  "Nursing care" = "養護型",
  "Dementia care" = "失智照顧型"
)

# Same colors as PPT.
type_colors <- c(
  "Long-term care" = "#2A6C96",
  "Nursing care" = "#4B9F93",
  "Dementia care" = "#D67A55"
)

# Set facility type order.
q3_type$Type <- factor(
  q3_type$Type,
  levels = names(type_labels)
)

q3_region$Type <- factor(
  q3_region$Type,
  levels = names(type_labels)
)

# Reverse region order for horizontal chart.
q3_region$Region <- factor(
  q3_region$Region,
  levels = c("East", "South", "Central", "North")
)


# UI.

# Web page with navbar.
ui <- navbarPage(
  "臺灣老人住宿型照顧機構分析",
  
  # Bootstrap 5 theme.
  # Same colors as PPT and no Google Fonts.
  theme = bs_theme(
    version = 5,
    bg = "#F7F5F0",
    fg = "#333333",
    primary = "#795744"
  ),
  
  # Shared header for 3 pages.
  header = div(
    class = "container-fluid py-3",
    
    # Load RWD CSS.
    tags$head(
      tags$style(
        HTML(responsive_css)
      )
    ),
    
    h2("臺灣老人住宿型照顧機構使用情形與區域差異分析"),
    
    p(
      class = "text-muted",
      "以 2024 年政府開放資料為例"
    ),
    
    p(
      "本研究針對長期照護型、養護型及失智照顧型機構，
      分析進住人數、區域差異及不同機構類型的使用情形。"
    ),
    
    p(
      "研究範圍不包含安養機構及老人公寓。"
    ),
    
    hr()
  ),
  
  # Define pages and contents.
  
  # Q1 page.
  tabPanel(
    "Q1 區域分布",
    
    h3("Q1｜進住人數與使用率分布"),
    
    p(
      "臺灣老人住宿型照顧機構的進住人數與使用率分布情形為何？"
    ),
    
    # Show 3 summary cards.
    fluidRow(
      
      # Total capacity.
      column(
        width = 4,
        
        card(
          class = "bg-white mb-3",
          
          card_body(
            p("可供進住名額"),
            
            # Show number and unit in same line.
            div(
              style = paste(
                "display: flex;",
                "align-items: baseline;",
                "gap: 8px;",
                "flex-wrap: wrap;"
              ),
              
              h2(
                style = "color: #F9766E; margin: 0;",
                format(
                  q1_total$Capacity,
                  big.mark = ","
                )
              ),
              
              # Keep unit color.
              span(
                style = "color: #333333; font-size: 1.2rem;",
                "人"
              )
            ),
            
            p(
              class = "text-muted mt-3 mb-0",
              "臺灣地區"
            )
          )
        )
      ),
      
      # Total residents.
      column(
        width = 4,
        
        card(
          class = "bg-white mb-3",
          
          card_body(
            p("實際進住人數"),
            
            div(
              style = paste(
                "display: flex;",
                "align-items: baseline;",
                "gap: 8px;",
                "flex-wrap: wrap;"
              ),
              
              h2(
                style = "color: #01C0C4; margin: 0;",
                format(
                  q1_total$Residents,
                  big.mark = ","
                )
              ),
              
              span(
                style = "color: #333333; font-size: 1.2rem;",
                "人"
              )
            ),
            
            p(
              class = "text-muted mt-3 mb-0",
              "臺灣地區"
            )
          )
        )
      ),
      
      # Total occupancy rate.
      column(
        width = 4,
        
        card(
          class = "bg-white mb-3",
          
          card_body(
            p("整體使用率"),
            
            h2(
              style = "color: #3976A3; margin: 0;",
              sprintf(
                "%.2f%%",
                q1_total$Occupancy_Rate_pct
              )
            ),
            
            p(
              class = "text-muted mt-3 mb-0",
              "臺灣地區"
            )
          )
        )
      )
    ),
    
    # Chart 1: Region comparison.
    card(
      class = "bg-white mb-3",
      
      card_header("各區域機構使用情形"),
      
      card_body(
        
        # Select metric.
        # Left is label, right is CSV column name.
        safeSelectInput(
          inputId = "q1_metric",
          label = "選擇分析指標",
          
          choices = c(
            "可供進住名額" = "Capacity",
            "實際進住人數" = "Residents",
            "使用率" = "Occupancy_Rate_pct"
          ),
          
          selected = "Occupancy_Rate_pct"
        ),
        
        # Match output ID in server.
        responsivePlotOutput("q1_plot"),
        
        fillable = FALSE
      )
    ),
    
    # Chart 2: Capacity vs residents.
    card(
      class = "bg-white mb-3",
      
      card_header("機構容量與進住人數比較"),
      
      card_body(
        responsivePlotOutput("q1_people_plot"),
        fillable = FALSE
      )
    ),
    
    # Q1 result.
    card(
      class = "bg-white mb-3",
      
      card_header("分析結果"),
      
      card_body(
        tags$ul(
          tags$li(
            "北部的可供進住名額與實際進住人數最多。"
          ),
          
          tags$li(
            "四個區域的機構使用率皆超過 80%。"
          ),
          
          tags$li(
            "北部使用率最高，東部使用率最低。"
          )
        ),
        
        p(
          class = "text-muted",
          "統計範圍：臺灣地區，不含金門及馬祖。"
        )
      )
    )
  ),
  
  
  # Q2 page.
  tabPanel(
    "Q2 縣市差異",
    
    h3("Q2｜不同縣市的機構使用率差異"),
    
    p(
      "不同縣市的老人住宿型照顧機構使用率有何差異？"
    ),
    
    # Chart 1: County ranking.
    card(
      class = "bg-white mb-3",
      
      card_header("各縣市使用率排名"),
      
      card_body(
        
        # Use 2 select boxes.
        # Each select takes half width.
        fluidRow(
          
          # County A (blue).
          column(
            width = 6,
            
            safeSelectInput(
              inputId = "q2_county_a",
              
              label = tags$span(
                style = "color: #2A6C96;",
                "縣市 A"
              ),
              
              choices = county_choices,
              selected = "Taichung City",
              width = "100%"
            )
          ),
          
          # County B (green).
          column(
            width = 6,
            
            safeSelectInput(
              inputId = "q2_county_b",
              
              label = tags$span(
                style = "color: #4B9F93;",
                "縣市 B"
              ),
              
              choices = county_choices,
              selected = "Changhua County",
              width = "100%"
            )
          )
        ),
        
        p(
          class = "text-muted",
          "請選擇兩個不同縣市，圖表將自動更新。"
        ),
        
        # More counties, need higher chart.
        responsivePlotOutput(
          "q2_rank_plot",
          height = "700px"
        ),
        
        p(
          class = "text-muted",
          "註：連江縣無符合研究範圍的可供進住名額，故不列入排名。"
        ),
        
        fillable = FALSE
      )
    ),
    
    # Chart 2: Compare 2 counties.
    card(
      class = "bg-white mb-3",
      
      card_header("縣市使用率比較"),
      
      card_body(
        responsivePlotOutput("q2_compare_plot"),
        
        p(
          class = "text-muted",
          "使用率差異不代表存在跨縣市入住的現象。"
        ),
        
        fillable = FALSE
      )
    ),
    
    # Q2 result.
    card(
      class = "bg-white mb-3",
      
      card_header("分析結果"),
      
      card_body(
        tags$ul(
          tags$li(
            "澎湖縣的機構使用率最高，金門縣最低。"
          ),
          
          tags$li(
            "臺中市使用率為 87.89%，彰化縣為 82.92%。"
          ),
          
          tags$li(
            "臺中與彰化的使用率相差 4.97 個百分點。"
          )
        ),
        
        p(
          class = "text-muted",
          "統計範圍：臺閩地區；連江縣因無法計算使用率而排除。"
        )
      )
    )
  ),
  
  
  # Q3 page.
  tabPanel(
    "Q3 機構類型",
    
    h3("Q3｜不同機構類型的使用率差異"),
    
    p(
      "不同類型的老人住宿型照顧機構使用率有何差異？"
    ),
    
    # Chart 1: Facility type comparison.
    card(
      class = "bg-white mb-3",
      
      card_header("機構類型使用率比較"),
      
      card_body(
        responsivePlotOutput("q3_type_plot"),
        fillable = FALSE
      )
    ),
    
    # Chart 2: Compare region and type.
    card(
      class = "bg-white mb-3",
      
      card_header("區域與機構類型交叉分析"),
      
      card_body(
        
        # Select all types or one type.
        safeSelectInput(
          inputId = "q3_selected_type",
          label = "選擇機構類型",
          
          choices = c(
            "全部機構類型" = "All",
            setNames(
              names(type_labels),
              type_labels
            )
          ),
          
          selected = "All"
        ),
        
        # Chart height depends on selected type.
        responsivePlotOutput(
          "q3_region_plot",
          height = "auto"
        ),
        
        p(
          class = "text-muted",
          "註：N/A 代表該區域無該類型的可供進住名額，並非使用率為 0%。"
        ),
        
        fillable = FALSE
      )
    ),
    
    # Q3 result.
    card(
      class = "bg-white mb-3",
      
      card_header("分析結果"),
      
      card_body(
        tags$ul(
          tags$li(
            "長期照護型機構使用率最高，達 94.41%。"
          ),
          
          tags$li(
            "養護型機構占整體容量約 96.3%。"
          ),
          
          tags$li(
            "東部長期照護型機構使用率接近 99%。"
          ),
          
          tags$li(
            "整體區域使用率無法完全反映個別機構類型的使用情形。"
          )
        ),
        
        p(
          class = "text-muted",
          "統計範圍：臺灣地區，不含金門及馬祖。"
        )
      )
    )
  ),
  
  
  # Shared footer for 3 pages.
  footer = div(
    class = "container-fluid py-3 text-muted",
    
    hr(),
    
    p("健康照護資料處理｜期末專題"),
    
    p(
      "資料來源：",
      
      tags$a(
        href = "https://data.gov.tw/dataset/6505",
        target = "_blank",
        "6-5-2 老人長期照護、養護及安養機構"
      )
    ),
    
    p("資料年度：2024 年"),
    
    p(
      "使用率 = 實際進住人數 ÷ 可供進住名額 × 100%"
    )
  )
)


# Server.

# Get input, return output and manage session.
server <- function(input, output, session) {
  
  
  # Q1 chart 1.
  # Change chart by selected metric.
  output$q1_plot <- renderCairoPlot(
    session = session,
    outputId = "q1_plot",
    height = 400,
    
    plot_func = function() {
      
      # Check input.
      req(input$q1_metric)
      
      # Set Y axis label.
      # Use English because WebR has font problem.
      metric_label <- switch(
        input$q1_metric,
        "Capacity" = "Capacity (people)",
        "Residents" = "Residents (people)",
        "Occupancy_Rate_pct" = "Occupancy Rate (%)"
      )
      
      # Set color by metric.
      metric_color <- switch(
        input$q1_metric,
        "Capacity" = "#F9766E",
        "Residents" = "#01C0C4",
        "Occupancy_Rate_pct" = "#3976A3"
      )
      
      # Set chart title.
      # Short title for mobile.
      metric_title <- switch(
        input$q1_metric,
        "Capacity" = "2024 Capacity by Region",
        "Residents" = "2024 Residents by Region",
        "Occupancy_Rate_pct" = "2024 Occupancy Rates by Region"
      )
      
      # Set rate axis from 0 to 100%.
      # Use auto range for other metrics.
      metric_limits <- if (
        input$q1_metric == "Occupancy_Rate_pct"
      ) {
        c(0, 110)
      } else {
        NULL
      }
      
      metric_breaks <- if (
        input$q1_metric == "Occupancy_Rate_pct"
      ) {
        seq(0, 100, 20)
      } else {
        waiver()
      }
      
      # Get column by selected metric.
      ggplot(
        q1_region,
        
        aes(
          x = Region,
          y = .data[[input$q1_metric]]
        )
      ) +
        
        geom_col(
          fill = metric_color,
          width = 0.6
        ) +
        
        # Show value on bar.
        # Add % or comma.
        geom_text(
          aes(
            label = if (
              input$q1_metric == "Occupancy_Rate_pct"
            ) {
              sprintf(
                "%.2f%%",
                .data[[input$q1_metric]]
              )
            } else {
              format(
                .data[[input$q1_metric]],
                big.mark = ",",
                trim = TRUE
              )
            }
          ),
          
          vjust = -0.5,
          family = plot_font_family
        ) +
        
        labs(
          title = metric_title,
          x = "Region",
          y = metric_label
        ) +
        
        # Set Y axis format and space for labels.
        scale_y_continuous(
          labels = function(x) {
            
            if (
              input$q1_metric == "Occupancy_Rate_pct"
            ) {
              paste0(x, "%")
            } else {
              format(
                x,
                big.mark = ",",
                trim = TRUE
              )
            }
          },
          
          limits = metric_limits,
          breaks = metric_breaks,
          
          expand = expansion(
            mult = c(0, 0.1)
          )
        ) +
        
        theme_minimal(
          base_size = 14,
          base_family = plot_font_family
        )
    }
  )
  
  
  # Q1 chart 2.
  # No need to update when metric changes.
  output$q1_people_plot <- renderCairoPlot(
    session = session,
    outputId = "q1_people_plot",
    height = 400,
    
    plot_func = function() {
      
      ggplot(
        q1_people,
        
        aes(
          x = Region,
          y = People,
          fill = Metric
        )
      ) +
        
        # Put 2 bars side by side.
        # Same position for bars and labels.
        geom_col(
          position = position_dodge(width = 0.75),
          width = 0.65
        ) +
        
        geom_text(
          aes(
            label = format(
              People,
              big.mark = ",",
              trim = TRUE
            )
          ),
          
          position = position_dodge(width = 0.75),
          vjust = -0.5,
          family = plot_font_family
        ) +
        
        labs(
          title = "2024 Capacity vs. Residents",
          x = "Region",
          y = "People",
          fill = NULL
        ) +
        
        scale_y_continuous(
          labels = function(x) {
            format(
              x,
              big.mark = ",",
              trim = TRUE
            )
          },
          
          expand = expansion(
            mult = c(0, 0.1)
          )
        ) +
        
        # Set colors and legend.
        scale_fill_manual(
          values = c(
            "Capacity" = "#F9766E",
            "Residents" = "#01C0C4"
          ),
          
          labels = c(
            "Capacity" = "Capacity",
            "Residents" = "Residents"
          )
        ) +
        
        theme_minimal(
          base_size = 14,
          base_family = plot_font_family
        ) +
        
        theme(
          legend.position = "top"
        )
    }
  )
  
  
  # Q2 reactive data.
  
  # Get selected counties for both charts.
  q2_selected <- reactive({
    
    # Check both inputs.
    req(
      input$q2_county_a,
      input$q2_county_b
    )
    
    c(
      input$q2_county_a,
      input$q2_county_b
    )
  })
  
  
  # Q2 chart 1.
  # County ranking.
  output$q2_rank_plot <- renderCairoPlot(
    session = session,
    outputId = "q2_rank_plot",
    height = 700,
    
    plot_func = function() {
      
      selected <- q2_selected()
      
      # Copy Q2 data.
      rank_data <- q2_valid
      
      # Default color is gray.
      rank_data$Group <- "Other"
      
      # Set group A and B.
      # Use A color if same county.
      rank_data$Group[
        rank_data$County == selected[2]
      ] <- "B"
      
      rank_data$Group[
        rank_data$County == selected[1]
      ] <- "A"
      
      # Sort counties by rate.
      ggplot(
        rank_data,
        
        aes(
          x = Rate,
          y = reorder(County, Rate)
        )
      ) +
        
        # Set bar color by group.
        geom_col(
          aes(fill = Group),
          width = 0.75
        ) +
        
        geom_text(
          aes(
            label = sprintf("%.2f%%", Rate)
          ),
          
          hjust = -0.15,
          family = plot_font_family
        ) +
        
        scale_fill_manual(
          values = county_colors,
          guide = "none"
        ) +
        
        # Show 0 to 100%.
        # Extra 10% space for labels.
        scale_x_continuous(
          labels = function(x) {
            paste0(x, "%")
          },
          
          breaks = seq(0, 100, 20),
          limits = c(0, 110),
          
          expand = expansion(mult = 0)
        ) +
        
        labs(
          title = "2024 County / City Occupancy Rates",
          x = "Occupancy Rate (%)",
          y = NULL
        ) +
        
        theme_minimal(
          base_size = 14,
          base_family = plot_font_family
        )
    }
  )
  
  
  # Q2 chart 2.
  # Compare selected counties.
  output$q2_compare_plot <- renderCairoPlot(
    session = session,
    outputId = "q2_compare_plot",
    height = 400,
    
    plot_func = function() {
      
      selected <- q2_selected()
      
      # Cannot select same county.
      validate(
        need(
          selected[1] != selected[2],
          "請選擇兩個不同的縣市進行比較。"
        )
      )
      
      # Only keep selected counties.
      selected_counties <- subset(
        q2_valid,
        County %in% selected
      )
      
      selected_counties$County <- factor(
        selected_counties$County,
        levels = selected
      )
      
      # Same group colors as chart 1.
      selected_counties$Group <- ifelse(
        selected_counties$County == selected[1],
        "A",
        "B"
      )
      
      ggplot(
        selected_counties,
        
        aes(
          x = County,
          y = Rate,
          fill = Group
        )
      ) +
        
        geom_col(
          width = 0.6
        ) +
        
        geom_text(
          aes(
            label = sprintf("%.2f%%", Rate)
          ),
          
          vjust = -0.5,
          family = plot_font_family
        ) +
        
        scale_fill_manual(
          values = county_colors,
          guide = "none"
        ) +
        
        scale_y_continuous(
          labels = function(x) {
            paste0(x, "%")
          },
          
          breaks = seq(0, 100, 20),
          limits = c(0, 110),
          
          expand = expansion(mult = 0)
        ) +
        
        labs(
          title = paste(
            selected[1],
            "vs.",
            selected[2]
          ),
          
          x = "County / City",
          y = "Occupancy Rate (%)"
        ) +
        
        theme_minimal(
          base_size = 14,
          base_family = plot_font_family
        )
    }
  )
  
  
  # Q3 chart 1.
  # Compare facility types.
  output$q3_type_plot <- renderCairoPlot(
    session = session,
    outputId = "q3_type_plot",
    height = 400,
    
    plot_func = function() {
      
      # Use total rate, not average rate.
      ggplot(
        q3_type,
        
        aes(
          x = Type,
          y = Rate
        )
      ) +
        
        geom_col(
          aes(fill = Type),
          width = 0.6
        ) +
        
        geom_text(
          aes(
            label = sprintf("%.2f%%", Rate)
          ),
          
          vjust = -0.5,
          family = plot_font_family
        ) +
        
        # Set colors by type.
        scale_fill_manual(
          values = type_colors,
          guide = "none"
        ) +
        
        scale_y_continuous(
          labels = function(x) {
            paste0(x, "%")
          },
          
          breaks = seq(0, 100, 20),
          limits = c(0, 110),
          
          expand = expansion(mult = 0)
        ) +
        
        labs(
          title = "2024 Occupancy by Facility Type",
          x = "Facility Type",
          y = "Occupancy Rate (%)"
        ) +
        
        theme_minimal(
          base_size = 14,
          base_family = plot_font_family
        )
    }
  )
  
  
  # Q3 chart 2.
  # Compare region and facility type.
  output$q3_region_plot <- renderCairoPlot(
    session = session,
    outputId = "q3_region_plot",
    
    # Set chart height by selected type.
    # All types: 700px.
    # One type: 300px.
    height = function() {
      
      if (is.null(input$q3_selected_type)) {
        return(700)
      }
      
      if (input$q3_selected_type == "All") {
        700
      } else {
        300
      }
    },
    
    plot_func = function() {
      
      req(input$q3_selected_type)
      
      # Default: all types.
      region_data <- q3_region
      
      if (input$q3_selected_type != "All") {
        
        region_data <- subset(
          region_data,
          Type == input$q3_selected_type
        )
      }
      
      ggplot(
        region_data,
        
        aes(
          x = Rate,
          y = Region
        )
      ) +
        
        # Only draw bars with valid rate.
        # Set bar width.
        geom_col(
          data = subset(
            region_data,
            !is.na(Rate)
          ),
          
          aes(fill = Type),
          width = 0.55
        ) +
        
        geom_text(
          data = subset(
            region_data,
            !is.na(Rate)
          ),
          
          aes(
            label = sprintf("%.2f%%", Rate)
          ),
          
          hjust = -0.15,
          family = plot_font_family
        ) +
        
        # No capacity = N/A, not 0%.
        geom_text(
          data = subset(
            region_data,
            is.na(Rate)
          ),
          
          aes(
            x = 3,
            label = "N/A"
          ),
          
          hjust = 0,
          color = "gray50",
          family = plot_font_family
        ) +
        
        # One chart for each type.
        # Same axis scale.
        facet_wrap(
          ~ Type,
          ncol = 1
        ) +
        
        scale_fill_manual(
          values = type_colors,
          guide = "none"
        ) +
        
        scale_x_continuous(
          labels = function(x) {
            paste0(x, "%")
          },
          
          breaks = seq(0, 100, 20),
          limits = c(0, 110),
          
          expand = expansion(mult = 0)
        ) +
        
        labs(
          title = "2024 Occupancy by Region and Type",
          x = "Occupancy Rate (%)",
          y = NULL
        ) +
        
        theme_minimal(
          base_size = 14,
          base_family = plot_font_family
        ) +
        
        theme(
          strip.text = element_text(
            face = "bold"
          )
        )
    }
  )
  
}


# Run Shiny App.
shinyApp(ui, server)