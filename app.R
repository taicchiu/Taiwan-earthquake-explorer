options(repos = c(CRAN = "https://cloud.r-project.org"))

library(shiny)
library(leaflet)
library(plotly)
library(bslib)
library(bsicons)
library(tidyverse)
library(sf)
library(RFOC)

# --- 1. 資料預處理 ---
dat1 <- read.csv("20261201150910.csv", skip = 9)[-1, ]
dat1 <- dat1[1:9]
dat1$Year <- substr(dat1$Date, 1, 4)
dat1$Month <- substr(dat1$Date, 6, 7)
dat1$DateTime <- paste(dat1$Date, dat1$Time)
dat1$lng_val <- as.numeric(dat1$Longitude)
dat1$lat_val <- as.numeric(dat1$Latitude)

dat1_sf <- st_as_sf(dat1, coords = c("Longitude", "Latitude"), crs = 4326)
dat1_sf$diffDate <- as.numeric(as.Date(dat1_sf$Date))
dat1_sf$ML <- as.numeric(dat1_sf$ML)
dat1_sf$CWA.Depth <- as.numeric(dat1_sf$CWA.Depth)
dat1_sf$strike1 <- as.numeric(dat1_sf$strike1)
dat1_sf$dip1 <- as.numeric(dat1_sf$dip1)
dat1_sf$slip1 <- as.numeric(dat1_sf$slip1)

# --- 2. UI part ---
ui <- page_navbar(
  title = "Taiwan Earthquake Event Explorer",
  theme = bs_theme(bootswatch = "lux", primary = "#2c3e50"),
  fillable = TRUE,

  header = tags$head(
    tags$style(HTML("
      /* 1. 強制Leaflet Popup內的圖片不要超出框框 */
      .leaflet-popup-content img {
        max-width: 100% !important;
        height: auto !important;
        display: block;
        margin: 5px auto;
      }

      /* 2. 強制滑鼠點擊Popup內容置中 */
      .leaflet-popup-content {
        text-align: center !important;
        width: auto !important;
      }

      /* 3. 調整滑鼠放置Popup內容置中 */
      .leaflet-tooltip {
        text-align: center;
        white-space: nowrap !important;
      }

      /* 調整日期選擇視窗的z-index */
      .datepicker {
        z-index: 9999 !important;
      }

      #date input {
        font-size: 12px !important;
        padding: 0px 0px !important;
        height: 50px !important;
      }
    "))
  ),

  sidebar = sidebar(
    title = "Data Filters",
    sliderInput("dep", "Depth (km)", min = 0, max = 315, value = c(0, 50)),
    sliderInput("ml", HTML("Magnitude (M<sub>L</sub>)"), min = 4, max = 8, value = c(4, 6), step = 0.1),
    dateRangeInput(
      "date", "Select Date",
      start = "2010-01-01", end = "2026-09-30",
      min = "2010-01-01", max = "2026-09-30"
    ),
    hr(),
    helpText(HTML(
      "<div style='font-size: 12px; color: #7f8c8d;'>
      Data source: Autobats Earthquake Catalog<br/>Author: Tai
      </div>"
    ))
  ),

  nav_panel(
    title = "Spatial Distribution",
    icon = bs_icon("map"),
    layout_column_wrap(
      width = 1/3,
      fill = FALSE,
      height = "120px",
      value_box(
        title = span("Total Events", style = "font-size: 16px;"),
        value = span(textOutput("count_text"), style = "font-size: 20px;"),
        showcase = bs_icon("activity", size = "0.5em"),
        theme = value_box_theme(bg = "#003c7b", fg = "#ffffff")
      ),
      value_box(
        title = span("Max Magnitude", style = "font-size: 16px;"),
        value = span(textOutput("max_ml_text"), style = "font-size: 20px;"),
        showcase = bs_icon("exclamation-triangle", size = "0.5em"),
        theme = value_box_theme(bg = "#a90000", fg = "#ffffff")
      ),
      value_box(
        title = span("Average Depth", style = "font-size: 16px;"),
        value = span(textOutput("avg_dep_text"), style = "font-size: 20px;"),
        showcase = bs_icon("chevron-double-down", size = "0.5em"),
        theme = value_box_theme(bg = "#783400", fg = "#ffffff")
      )
    ),
    card(
      full_screen = TRUE,
      card_header("Distribution Map (Click event to see focal mechanism)"),
      leafletOutput("eqmap", height = "600px")
    )
  ),

  nav_panel(
    title = "Statistical Analysis",
    icon = bs_icon("bar-chart"),
    layout_column_wrap(
      width = 1/2,
      card(
        card_header("Temporal Trends"),
        plotlyOutput("stat1")
      ),
      card(
        card_header("Magnitude vs Depth"),
        plotlyOutput("stat2")
      )
    )
  )
)

# --- 3. Server ---
server <- function(input, output, session) {

  depth_bins <- c(0, 10, 20, 30, 50, 100, 200, 300, 315)
  pal <- colorBin(palette = "inferno", domain = c(0, 315), bins = depth_bins, reverse = TRUE)
  radius_lookup <- c("4" = 8, "5" = 12, "6" = 16, "7" = 20, "8" = 24)

  # 為每次點擊建立獨立 resource path，避免瀏覽器快取舊圖
  img_dir <- tempfile("beachball_")
  dir.create(img_dir, recursive = TRUE)
  addResourcePath("bb_img", img_dir)
  onStop(function() {
    unlink(img_dir, recursive = TRUE)
  })

  filtered_data <- reactive({
    dat1_sf %>%
      filter(
        ML >= input$ml[1], ML <= input$ml[2],
        diffDate >= as.numeric(input$date[1]),
        diffDate <= as.numeric(input$date[2]),
        CWA.Depth >= input$dep[1], CWA.Depth <= input$dep[2]
      )
  })

  # 限制顯示上限並附上 row_id，方便點擊 marker 時精準對應資料列
  map_data <- reactive({
    res <- filtered_data()
    if (nrow(res) == 0) return(res)

    display_res <- res %>% mutate(row_id = row_number())
    display_res$ml_floor <- as.character(floor(display_res$ML))
    display_res$marker_radius <- radius_lookup[display_res$ml_floor]
    display_res$marker_radius[is.na(display_res$marker_radius)] <- 5
    display_res
  })

  dynamic_legend_html <- reactive({
    slider_min <- max(4, min(8, floor(input$ml[1])))
    slider_max <- max(4, min(8, floor(input$ml[2])))
    active_levels <- as.character(slider_min:slider_max)

    max_rad <- max(radius_lookup)
    svg_max_wh <- max_rad * 2 + 4

    legend_items <- lapply(active_levels, function(lvl) {
      rad <- radius_lookup[lvl]
      svg_h <- rad * 2 + 4

      paste0(
        '<div style="display:flex; align-items:center; gap:8px; margin-top:4px;">',
        '<svg width="', svg_max_wh, '" height="', svg_h, '">',
        '<circle cx="', max_rad + 2, '" cy="', rad + 2, '" r="', rad, '" fill="#888" opacity="0.6"/>',
        '</svg> ', lvl, ' - ', as.numeric(lvl) + 1,
        '</div>'
      )
    })

    paste0(
      '<div style="background: white; padding: 10px; border-radius: 5px; ',
      'border: 1px solid #ccc; font-size: 13px;">',
      '<b>Magnitude (M<sub>L</sub>)</b><br/>',
      paste(legend_items, collapse = ""),
      '</div>'
    )
  })

  output$count_text <- renderText({ nrow(filtered_data()) })
  output$max_ml_text <- renderText({
    val <- max(filtered_data()$ML, na.rm = TRUE)
    if (is.infinite(val)) "0" else val
  })
  output$avg_dep_text <- renderText({
    val <- round(mean(filtered_data()$CWA.Depth, na.rm = TRUE), 1)
    if (is.nan(val)) "0 km" else paste(val, "km")
  })

  # 初始化地圖基底
  output$eqmap <- renderLeaflet({
    leaflet() %>%
      addProviderTiles(providers$Esri.WorldGrayCanvas)%>%
      setView(lng = 120.95, lat = 23.7, zoom = 7) %>%
      addLegend(pal = pal, values = c(0, 315), title = "Depth (km)", position = "bottomright")
  })

  # 篩選條件變更時動態更新 markers 與 magnitude 圖例
  observe({
    df <- map_data()
    proxy <- leafletProxy("eqmap", session = session) %>%
      clearPopups() %>%
      clearMarkers() %>%
      removeControl("ml_legend")

    if (nrow(df) > 0) {
      proxy <- proxy %>%
        addCircleMarkers(
          data = df,
          lng = ~lng_val,
          lat = ~lat_val,
          layerId = ~as.character(row_id),
          radius = ~marker_radius,
          color = "white",
          weight = 1,
          fillColor = ~pal(CWA.Depth),
          fillOpacity = 0.7,
          label = ~lapply(paste0(
            "<div style='font-size: 12px; font-family: sans-serif; text-align: left;'>",
            "<b>Time: </b>", DateTime, "<br/>",
            "<b>Magnitude (M<sub>L</sub>): </b>", ML, "<br/>",
            "<b>Depth: </b>", CWA.Depth, " km<br/>",
            "<b>Location: </b>", round(as.numeric(lng_val), 3), "°E, ",
            round(as.numeric(lat_val), 3), "°N",
            "</div>"
          ), htmltools::HTML)
        )
    }

    proxy %>%
      addControl(
        html = dynamic_legend_html(),
        position = "bottomleft",
        layerId = "ml_legend"
      )
  })

  # 點擊 marker 時即時生成該筆事件的 beachball 並顯示 popup
  observeEvent(input$eqmap_marker_click, {
    click <- input$eqmap_marker_click
    req(click$id)

    df <- map_data()
    row_idx <- which(as.character(df$row_id) == as.character(click$id))
    req(length(row_idx) == 1)

    ev <- df[row_idx[1], ]
    fname <- paste0("bb_", as.numeric(Sys.time()) * 1000, "_", sample.int(1e6, 1), ".png")
    fpath <- file.path(img_dir, fname)

    png(fpath, width = 320, height = 250, res = 99, bg = "white")
    par(mar = c(2, 2, 3, 2), cex.main = 0.95, cex.lab = 0.95)
    mc <- CONVERTSDR(ev$strike1, ev$dip1, ev$slip1)
    plotMEC(mc, detail = 0, up = FALSE)
    #title(main = paste0(ev$DateTime, " (ML ", ev$ML, ")"), cex.main = 0.9)
    dev.off()

    popup_html <- paste0(
      "<div style='min-width: 240px;'>",
      "<img src='bb_img/", fname, "' style='width: 260px; height: auto;' />",
      "<div style='font-size: 12px; margin-top: 4px;'>",
      "Strike/Dip/Rake: ", round(ev$strike1, 1), "° / ",
      round(ev$dip1, 1), "° / ", round(ev$slip1, 1), "°",
      "</div></div>"
    )

    leafletProxy("eqmap", session = session) %>%
      clearPopups() %>%
      addPopups(
        lng = click$lng,
        lat = click$lat,
        popup = popup_html,
        layerId = "beachball_popup"
      )
  })

  output$stat1 <- renderPlotly({
    dd <- data.frame(xtabs(~Year + Month, filtered_data()))
    dd$Year <- as.factor(dd$Year)
    plot_ly(dd, x = ~Month, y = ~Freq, color = ~Year,
            type = "scatter", mode = "lines+markers") %>%
      layout(
        xaxis = list(title = "Month"),
        yaxis = list(title = "Number of Events"),
        margin = list(l = 60, b = 60, r = 20, t = 40),
        showlegend = TRUE
      )
  })

  output$stat2 <- renderPlotly({
    plot_ly(
      filtered_data() %>% mutate(Year = as.factor(Year)),
      x = ~ML, y = ~CWA.Depth, color = ~Year, mode = "markers",
      marker = list(opacity = 1)
    ) %>%
      add_markers() %>%
      layout(
        xaxis = list(
          title = "Magnitude (M<sub>L</sub>)",
          showticklabels = TRUE,
          range = c(input$ml[1], input$ml[2])
        ),
        yaxis = list(
          title = "Depth (km)",
          showticklabels = TRUE,
          range = c(input$dep[2], input$dep[1])
        ),
        margin = list(l = 60, b = 60, r = 20, t = 40)
      )
  })
}

shinyApp(ui, server)