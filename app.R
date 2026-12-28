library(shiny)
library(surveillance)
library(bslib)
library(ggplot2)
library(dplyr)
library(tidyr)

load("kerala_fire_model.RData")

# --- Prepare the model output once, when the app starts ---

# Real calendar dates (Monday of each week). Model files created before this
# update don't contain week_dates, so rebuild them (exact for 2021-2025).
if (!exists("week_dates")) {
  week_dates <- as.Date("2021-01-04") + 7 * (seq_len(nrow(fire_sts@observed)) - 1)
}

fit_rows  <- fire_model_FINAL$control$subset   # hhh4 skips the first week (it needs a "last week")
fit_end   <- predict(fire_model_FINAL, type = "endemic")
fit_ar    <- predict(fire_model_FINAL, type = "epi.own")
fit_ne    <- predict(fire_model_FINAL, type = "epi.neighbours")
raw_obs   <- fire_sts@observed[fit_rows, , drop = FALSE]
fit_dates <- week_dates[fit_rows]

date_min     <- min(fit_dates)
date_max     <- max(fit_dates)
data_through <- max(week_dates) + 6   # last day (Sunday) of the last complete week

district_names <- sort(colnames(fit_end))


ui <- page_sidebar(
  title = "Kerala Thermal Anomaly Intelligence",
  theme = bs_theme(version = 5, bootswatch = "darkly"),

  sidebar = sidebar(
    title = "Analysis Controls",
    selectInput(
      inputId = "selected_unit",
      label = "Select Area:",
      choices = c("Kerala", district_names),
      selected = "Kerala"
    ),
    tags$label("Quick Select:", class = "form-label"),
    div(
      class = "d-flex flex-wrap gap-1 mb-2",
      actionButton("range_3m",  "3 months",  class = "btn-sm btn-outline-light"),
      actionButton("range_6m",  "6 months",  class = "btn-sm btn-outline-light"),
      actionButton("range_12m", "12 months", class = "btn-sm btn-outline-light"),
      actionButton("range_all", "All",       class = "btn-sm btn-outline-light")
    ),
    sliderInput(
      inputId = "date_range",
      label = "Date Range:",
      min = date_min, max = date_max,
      value = c(date_min, date_max),
      timeFormat = "%b %Y",
      width = "100%"
    ),
    hr(),
    uiOutput("stats_display"),
    hr(),


    accordion(
      accordion_panel(
        "1. The 1km Grid Rule (Data Source)",
        p("Data is sourced from NASA FIRMS (VIIRS/MODIS) thermal anomaly sensors. The y-axis represents the raw count of 1km by 1km grid squares that emitted extreme heat during that week. The satellite does not measure the physical size of the fire. A high number means many distinct grids were triggered, which could be dozens of small fires or a few massive ones stretching across multiple kilometers.")
      ),
      accordion_panel(
        "2. Agriculture vs. Wildfire",
        p("These detections represent extreme thermal anomalies, not strictly forest fires. The context changes by geography. In heavily forested districts like Wayanad or Idukki, spikes generally indicate true vegetation wildfires. However, in wetland and coastal districts with zero forest cover like Alappuzha, these hotspots represent seasonal agricultural clearing, specifically post-harvest paddy stubble burning in the Kuttanad region.")
      ),
      accordion_panel(
        "3. Mathematical Risk Layers",
        p("The model deconstructs risk into three sources. Endemic (Red) is the baseline environmental risk driven by constant seasonal factors. Autoregressive (Blue) represents local heat recurrence, meaning a fire in a district increases the odds of more fires in that exact same district. Spatiotemporal (Orange) is neighborhood spread, representing the risk of fire activity spilling over the border from directly adjacent districts.")
      )
    )
  ),

  # TOP CARD
  card(
    full_screen = TRUE,
    card_header(span(bsicons::bs_icon("layers"), " Deconstructed Thermal Risk Analysis")),
    plotOutput("distPlot", height = "500px")
  ),

  # BOTTOM SECTION
  accordion(
    open = FALSE,
    accordion_panel(
      title = span(bsicons::bs_icon("info-circle"), " How to Read This Data"),
      value = "instructions",
      uiOutput("plain_english_explanation")
    )
  )
)

server <- function(input, output, session) {

  # Quick-select buttons move the slider to the last N months
  set_range <- function(months = NULL) {
    start <- if (is.null(months)) {
      date_min
    } else {
      max(date_min, seq(date_max, length.out = 2, by = paste0("-", months, " months"))[2])
    }
    updateSliderInput(session, "date_range", value = c(start, date_max))
  }
  observeEvent(input$range_3m,  set_range(3))
  observeEvent(input$range_6m,  set_range(6))
  observeEvent(input$range_12m, set_range(12))
  observeEvent(input$range_all, set_range(NULL))

  plot_data <- reactive({
    is_total <- (input$selected_unit == "Kerala")

    if (is_total) {
      df <- data.frame(
        Date = fit_dates,
        Endemic = rowSums(fit_end),
        Autoregressive = rowSums(fit_ar),
        Spatiotemporal = rowSums(fit_ne),
        Observed = rowSums(raw_obs)
      )
    } else {
      df <- data.frame(
        Date = fit_dates,
        Endemic = fit_end[, input$selected_unit],
        Autoregressive = fit_ar[, input$selected_unit],
        Spatiotemporal = fit_ne[, input$selected_unit],
        Observed = raw_obs[, input$selected_unit]
      )
    }

    df %>% filter(Date >= input$date_range[1] & Date <= input$date_range[2])
  })

  output$stats_display <- renderUI({
    df <- plot_data()
    tagList(
      p(strong("Region: "), input$selected_unit),
      p(strong("Thermal Anomalies in View: "), sum(df$Observed, na.rm = TRUE)),
      p(strong("Avg Weekly Risk Score: "), round(mean(df$Endemic + df$Autoregressive + df$Spatiotemporal, na.rm = TRUE), 2)),
      p(strong("Data Updated Through: "), format(data_through, "%d %b %Y"))
    )
  })

  output$distPlot <- renderPlot({
    df <- plot_data()
    validate(need(nrow(df) >= 2, "Please select a wider date range."))

    df_long <- df %>%
      pivot_longer(
        cols = c(Endemic, Autoregressive, Spatiotemporal),
        names_to = "Component",
        values_to = "Risk"
      ) %>%
      mutate(Component = factor(Component, levels = c("Spatiotemporal", "Autoregressive", "Endemic")))

    # Axis labels adapt to the zoom level: weeks, months, or quarters
    span_days <- as.numeric(diff(range(df$Date)))
    if (span_days <= 200) {
      x_scale <- scale_x_date(date_breaks = "2 weeks", date_labels = "%d %b", date_minor_breaks = "1 week",
                              expand = expansion(mult = 0.01))
    } else if (span_days <= 800) {
      x_scale <- scale_x_date(date_breaks = "1 month", date_labels = "%b %Y",
                              expand = expansion(mult = 0.01))
    } else {
      x_scale <- scale_x_date(date_breaks = "3 months", date_labels = "%b %Y", date_minor_breaks = "1 month",
                              expand = expansion(mult = 0.01))
    }

    ggplot() +
      geom_area(data = df_long, aes(x = Date, y = Risk, fill = Component), alpha = 0.8) +
      geom_point(data = df, aes(x = Date, y = Observed), color = "white", size = 1.2, alpha = 0.7) +
      scale_fill_manual(values = c(
        "Endemic" = "#FF0000",
        "Autoregressive" = "#0055ff",
        "Spatiotemporal" = "#ff8c00"
      )) +
      x_scale +
      labs(y = "Thermal Anomalies Detected", x = NULL, fill = "Risk Source") +
      theme_minimal(base_size = 15) +
      theme(
        panel.grid.major = element_line(color = "gray30"),
        panel.grid.minor = element_line(color = "gray20"),
        text = element_text(color = "white"),
        axis.text = element_text(color = "gray80"),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "top",
        legend.background = element_rect(fill = "#212529", color = NA),
        legend.text = element_text(color = "white"),
        plot.background = element_rect(fill = "#212529", color = NA),
        panel.background = element_rect(fill = "#212529", color = NA)
      )
  })

  output$plain_english_explanation <- renderUI({
    current_area <- input$selected_unit

    HTML(paste0(
      "<p>This graph breaks down the estimated environmental and mathematical drivers of thermal anomalies for <b>", current_area, "</b>.</p>",
      "<p><b>The White Dots:</b> These are the actual, physical thermal anomalies detected by NASA's VIIRS and MODIS satellites.</p>",
      "<p><b>The Red Area (Endemic Risk):</b> This is the baseline environmental threat. It rises when the land surface temperature spikes and local vegetation dries out. When this is high, the region is a powder keg waiting for a spark.</p>",
      "<p><b>The Blue Area (Autoregressive Spread):</b> This represents localized fire persistence. If a fire started here last week, the blue spike shows the estimated risk of the event continuing to burn and igniting nearby dry fuel.</p>",
      "<p><b>The Orange Area (Spatiotemporal Spillover):</b> This is the border threat. This represents fires actively crossing over from neighboring districts into this area.</p>",
      "<p><b>The Bottom Line:</b> If the blue or orange areas are peaking, you are looking at an active, spreading outbreak. If the red area is high but there are no white dots, the environment is critically dry but an ignition source has not yet triggered an event.</p>"
    ))
  })
}

shinyApp(ui = ui, server = server)
