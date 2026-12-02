# 載入網頁、繪圖與資料轉換套件
library(shiny)
library(ggplot2)
library(tidyr)
library(bslib)

# Read data.
q1 <- read.csv("data/Q1_summary.csv")
q2 <- read.csv("data/Q2_county_summary_2024.csv")
q3_region <- read.csv("data/Q3_region_type_summary_2024.csv")
q3_type <- read.csv("data/Q3_type_summary_2024.csv")


# ===== 共用設定 =====

# 使用預設無襯線字型，避免 WebR 字型相容性問題
plot_font_family <- "sans"

# 統一使用原生 HTML 下拉選單
# 避免 Selectize 的文字輸入框被密碼管理工具誤判
safeSelectInput <- function(...) {
  shiny::selectInput(
    ...,
    selectize = FALSE
  )
}

# ===== 響應式網頁設計 RWD =====

# 統一設定圖表最小寬度
plot_min_width <- 640

# 共用圖表容器
# 電腦版依照可用空間自動調整寬度
# 手機版保留最小繪圖寬度，並允許局部橫向捲動
responsivePlotOutput <- function(
    outputId,
    height = "400px",
    min_width = plot_min_width
) {
  div(
    class = "responsive-plot-container",
    
    # 手機版操作提示
    div(
      class = "plot-scroll-hint",
      "← 可左右滑動查看完整圖表 →"
    ),
    
    # 外層容器負責橫向捲動
    div(
      class = "plot-scroll-wrapper",
      tabindex = "0",
      role = "region",
      `aria-label` = "可橫向捲動的資料圖表",
      
      # 內層容器維持圖表最小寬度
      div(
        class = "plot-scroll-content",
        style = paste0(
          "min-width: ",
          min_width,
          "px;"
        ),
        
        shiny::plotOutput(
          outputId = outputId,
          width = "100%",
          height = height,
          fill = FALSE
        )
      )
    )
  )
}

# 共用 RWD CSS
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

  .plot-scroll-content .shiny-plot-output {
    width: 100%;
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


# ===== Q1 資料處理 =====

# 排除臺灣地區合計，只保留四個區域
q1_region <- subset(q1, Region != "Taiwan total")

# 取得臺灣地區合計資料，供統計摘要卡片使用
q1_total <- subset(q1, Region == "Taiwan total")

# 使用 factor 設定區域顯示順序
q1_region$Region <- factor(
  q1_region$Region,
  levels = c("North", "Central", "South", "East")
)

# 將容量與進住人數由寬格式轉為長格式，方便繪製並排長條圖
q1_people <- pivot_longer(
  q1_region,
  cols = c(Capacity, Residents),
  names_to = "Metric",
  values_to = "People"
)


# ===== Q2 資料處理 =====

# 排除無法計算使用率的縣市（連江縣）
q2_valid <- subset(q2, !is.na(Rate))

# 英文縣市名稱與中文顯示名稱的對照表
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

# 建立兩個縣市選單共用的選項
# 網頁選單顯示中文，圖表使用原本的英文資料
county_choices <- setNames(
  q2_valid$County,
  county_labels[q2_valid$County]
)

# 設定縣市比較使用的固定配色
county_colors <- c(
  "A" = "#2A6C96",
  "B" = "#4B9F93",
  "Other" = "#9BA3AE"
)


# ===== Q3 資料處理 =====

# 機構類型的中英文對照表，供網頁選單使用
type_labels <- c(
  "Long-term care" = "長期照護型",
  "Nursing care" = "養護型",
  "Dementia care" = "失智照顧型"
)

# 各機構類型固定使用與簡報一致的顏色
type_colors <- c(
  "Long-term care" = "#2A6C96",
  "Nursing care" = "#4B9F93",
  "Dementia care" = "#D67A55"
)

# 固定兩份資料的機構類型順序
q3_type$Type <- factor(
  q3_type$Type,
  levels = names(type_labels)
)

q3_region$Type <- factor(
  q3_region$Type,
  levels = names(type_labels)
)

# 水平長條圖由下往上排列，因此反向設定 levels
q3_region$Region <- factor(
  q3_region$Region,
  levels = c("East", "South", "Central", "North")
)


# ===== UI 網頁介面 =====

# 包含導覽列的網頁
ui <- navbarPage(
  "臺灣老人住宿型照顧機構分析",
  
  # 設定 Bootstrap 5 主題，沿用期中簡報的米白與棕色
  # 使用瀏覽器預設字型，不另外下載 Google Fonts
  theme = bs_theme(
    version = 5,
    bg = "#F7F5F0",
    fg = "#333333",
    primary = "#795744"
  ),
  
  # 三個分頁共用的研究背景
  header = div(
    class = "container-fluid py-3",
    
    # 載入全域響應式圖表樣式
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
  
  # 定義個別分頁跟它的內容
  
  # ----- Q1 分頁 -----
  tabPanel(
    "Q1 區域分布",
    
    h3("Q1｜進住人數與使用率分布"),
    
    p(
      "臺灣老人住宿型照顧機構的進住人數與使用率分布情形為何？"
    ),
    
    # 使用 Bootstrap 網格配置三張統計摘要卡片
    fluidRow(
      
      # 可供進住名額
      column(
        width = 4,
        
        card(
          class = "bg-white mb-3",
          
          card_body(
            p("可供進住名額"),
            
            # 將人數單位與數值放在同一行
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
              
              # 單位維持深灰色，不使用數值的顏色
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
      
      # 實際進住人數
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
      
      # 整體使用率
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
    
    # 第一張圖：互動式區域指標比較
    card(
      class = "bg-white mb-3",
      
      card_header("各區域機構使用情形"),
      
      card_body(
        
        # 選擇分析指標：左側為顯示名稱，右側為 CSV 欄位名稱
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
        
        # 透過 ID 對應 server 中的 renderPlot
        responsivePlotOutput("q1_plot"),
        
        fillable = FALSE
      )
    ),
    
    # 第二張圖：容量與進住人數比較
    card(
      class = "bg-white mb-3",
      
      card_header("機構容量與進住人數比較"),
      
      card_body(
        responsivePlotOutput("q1_people_plot"),
        fillable = FALSE
      )
    ),
    
    # Q1 研究發現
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
  
  
  # ----- Q2 分頁 -----
  tabPanel(
    "Q2 縣市差異",
    
    h3("Q2｜不同縣市的機構使用率差異"),
    
    p(
      "不同縣市的老人住宿型照顧機構使用率有何差異？"
    ),
    
    # 第一張圖：縣市選擇與排名
    card(
      class = "bg-white mb-3",
      
      card_header("各縣市使用率排名"),
      
      card_body(
        
        # 使用兩個獨立選單取代原本的多選選單
        # 每個選單各占一半寬度
        fluidRow(
          
          # 縣市 A，使用藍色對應圖表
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
          
          # 縣市 B，使用綠色對應圖表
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
        
        # 縣市較多，因此設定較高的圖表顯示區域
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
    
    # 第二張圖：自訂兩個縣市進行比較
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
    
    # Q2 研究發現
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
  
  
  # ----- Q3 分頁 -----
  tabPanel(
    "Q3 機構類型",
    
    h3("Q3｜不同機構類型的使用率差異"),
    
    p(
      "不同類型的老人住宿型照顧機構使用率有何差異？"
    ),
    
    # 第一張圖：三類機構整體使用率
    card(
      class = "bg-white mb-3",
      
      card_header("機構類型使用率比較"),
      
      card_body(
        responsivePlotOutput("q3_type_plot"),
        fillable = FALSE
      )
    ),
    
    # 第二張圖：區域與機構類型交叉分析
    card(
      class = "bg-white mb-3",
      
      card_header("區域與機構類型交叉分析"),
      
      card_body(
        
        # 第二張圖：可選擇全部機構類型或其中一類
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
        
        # 圖表高度由 Server 根據選取的機構類型動態決定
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
    
    # Q3 研究發現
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
  
  
  # 三個分頁共用的頁尾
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


# ===== Server 運算邏輯 =====

# input 接收使用者操作，output 將結果傳回 UI，session 管理使用者連線
server <- function(input, output, session) {
  
  
  # ----- Q1 第一張圖：依使用者選擇切換分析指標 -----
  output$q1_plot <- renderPlot({
    
    # 確保選單已完成初始化
    req(input$q1_metric)
    
    # 根據選單設定 Y 軸標題
    # 圖表內使用英文，避免 WebR 缺少中文字型
    metric_label <- switch(
      input$q1_metric,
      "Capacity" = "Capacity (people)",
      "Residents" = "Residents (people)",
      "Occupancy_Rate_pct" = "Occupancy Rate (%)"
    )
    
    # 根據選單切換長條顏色
    metric_color <- switch(
      input$q1_metric,
      "Capacity" = "#F9766E",
      "Residents" = "#01C0C4",
      "Occupancy_Rate_pct" = "#3976A3"
    )
    
    # 根據選單動態設定圖表標題
    # 縮短英文標題，降低窄螢幕顯示時被裁切的可能
    metric_title <- switch(
      input$q1_metric,
      "Capacity" = "2024 Capacity by Region",
      "Residents" = "2024 Residents by Region",
      "Occupancy_Rate_pct" = "2024 Occupancy Rates by Region"
    )
    
    # 使用率固定顯示 0 至 100% 的刻度
    # 人數類型的指標則依照資料範圍自動設定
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
    
    # .data[[...]] 透過字串動態取得對應的資料欄位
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
      
      # 長條上方的數字：使用率加百分比，其餘使用千分位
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
      
      # Y 軸刻度格式隨指標切換，上方保留空間給數值標籤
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
  })
  
  
  # ----- Q1 第二張圖：容量與實際進住人數並排比較 -----
  # 不依賴選單，因此切換 Q1 指標不會觸發這張圖重新繪製
  output$q1_people_plot <- renderPlot({
    
    ggplot(
      q1_people,
      
      aes(
        x = Region,
        y = People,
        fill = Metric
      )
    ) +
      
      # position_dodge 將長條並排，並讓數值標籤與長條對齊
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
      
      # 依 Metric 指定顏色與圖例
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
  })
  
  
  # ----- Q2 共用反應式資料 -----
  
  # reactive 整合兩個選單的輸入，供兩張圖表共用
  q2_selected <- reactive({
    
    # 確保兩個選單都已完成初始化
    req(
      input$q2_county_a,
      input$q2_county_b
    )
    
    c(
      input$q2_county_a,
      input$q2_county_b
    )
  })
  
  
  # ----- Q2 第一張圖：縣市使用率排名 -----
  output$q2_rank_plot <- renderPlot({
    
    selected <- q2_selected()
    
    # 建立區域排名圖使用的暫存資料
    rank_data <- q2_valid
    
    # 預設所有縣市使用灰色
    rank_data$Group <- "Other"
    
    # 分別標記縣市 A 與縣市 B
    # 若選到相同縣市，排名圖保留縣市 A 的藍色
    rank_data$Group[
      rank_data$County == selected[2]
    ] <- "B"
    
    rank_data$Group[
      rank_data$County == selected[1]
    ] <- "A"
    
    # reorder 依使用率排列縣市，使用水平長條呈現
    ggplot(
      rank_data,
      
      aes(
        x = Rate,
        y = reorder(County, Rate)
      )
    ) +
      
      # 根據 A、B 或其他縣市設定長條顏色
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
      
      # 刻度顯示至 100%，額外留 10 個百分點的空間給標籤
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
  })
  
  
  # ----- Q2 第二張圖：自訂兩個縣市比較 -----
  output$q2_compare_plot <- renderPlot({
    
    selected <- q2_selected()
    
    # 驗證兩個選單選擇的縣市是否不同
    validate(
      need(
        selected[1] != selected[2],
        "請選擇兩個不同的縣市進行比較。"
      )
    )
    
    # 篩選出使用者選取的縣市，並依選取順序排列
    selected_counties <- subset(
      q2_valid,
      County %in% selected
    )
    
    selected_counties$County <- factor(
      selected_counties$County,
      levels = selected
    )
    
    # 使用 Group 區分縣市 A 與 B，確保顏色與排名圖一致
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
  })
  
  
  # ----- Q3 第一張圖：三類機構整體使用率 -----
  output$q3_type_plot <- renderPlot({
    
    # 使用事先計算的整體使用率，不直接平均各區域使用率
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
      
      # 套用共用的機構類型色票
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
  })
  
  
  # ----- Q3 第二張圖：區域與機構類型交叉比較 -----
  output$q3_region_plot <- renderPlot({
    
    req(input$q3_selected_type)
    
    # 預設保留全部機構類型；選擇單一類型時再篩選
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
      
      # 只對有使用率的資料繪製長條和百分比標籤
      # width 控制柱體粗細，避免長條過寬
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
      
      # 無可供進住名額時使用率無法計算，標示 N/A 而非 0%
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
      
      # facet_wrap 依機構類型拆成子圖，每列一張並共用座標尺度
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
    
  }, height = function() {
    
    # 根據選取的機構類型動態調整圖表高度
    # 全部類型需要顯示三張子圖，因此保留較大的高度
    # 單一類型只需要顯示四個區域，因此縮小高度
    if (is.null(input$q3_selected_type)) {
      return(700)
    }
    
    if (input$q3_selected_type == "All") {
      700
    } else {
      300
    }
  })
  
}


# 結合 UI 與 Server 並啟動 Shiny App
shinyApp(ui, server)