# Biodiversity Impact Explorer – shinylive version
# ---------------------------------------------------------------------------
# Differences to output/shiny/app.R:
#  * no shinyWidgets / ggplot2 / ggplotly  -> smaller download, faster in WASM
#  * maps are pre-rendered PNGs (build_site_assets.R), loaded by the browser
#  * map filter bug fixed (multi-word crop groups and "oilpalm " never matched)
#  * clear message for combinations without a map (e.g. Pasture + crop group)
#  * start page lives outside the app (static index.html, loads fast)
# ---------------------------------------------------------------------------
library(shiny)
library(bslib)
library(dplyr)
library(plotly)

# Where the map PNGs live -----------------------------------------------------
IN_BROWSER <- grepl("emscripten", R.version$platform)
if (IN_BROWSER) {
  # absolute URL: relative paths would be resolved inside shinylive's
  # service-worker scope and return 404
  SITE     <- "https://vrouns.github.io/global-agricultural-intensification-biodiversity/"
  MAP_BASE <- paste0(SITE, "maps/")
  START_URL <- SITE
} else {
  addResourcePath("maps", normalizePath("../site_maps"))   # local testing
  MAP_BASE <- "maps/"
  START_URL <- "#"
}

data_type  <- readRDS("data_app.rds")
map_lookup <- readRDS("map_lookup.rds")

lvl_intensity <- c("Abandoned", "High", "Medium", "Low")
lvl_landuse   <- c("Abandoned", "Cropland", "Plantation", "Pasture")
lvl_region    <- c("Brazil", "Peru", "Other South America", "Guatemala",
                   "Other North America", "Indonesia", "Other Asia and Pacific",
                   "DR Congo", "Tanzania", "Other Africa", "Europe")

cols <- c(
  "High" = "#01665e", "Medium" = "#35978f", "Low" = "#80cdc1", "Abandoned" = "#DCD4D0",
  "Cropland" = "#8c510a", "Pasture" = "#dfc27d", "Plantation" = "#bf812d",
  "Brazil" = "#900000", "Peru" = "#ee2400", "Other South America" = "#FFB2B2",
  "Guatemala" = "#5588ff", "Other North America" = "#9CC9EE",
  "Indonesia" = "#762a83", "Other Asia and Pacific" = "#c2a5cf",
  "DR Congo" = "#6B990F", "Tanzania" = "#A3CC51", "Other Africa" = "#E5FFB2",
  "Europe" = "#E69F60",
  "bananas" = "#e3b505", "leguminous crops" = "#5B8E8A", "maize" = "#588157",
  "plantain" = "#AA7711", "oilpalm" = "#D81E5B", "cocoa" = "#C47F45",
  "other cereals" = "#8CD790", "other crops" = "#B9B0AB",
  "other fruits and nuts" = "#FFA420", "other oilseed crops" = "#F0544F",
  "rice" = "#4F6D4E", "soybeans" = "#BE6C77",
  "sugar beverage and spice crops" = "#8E6C88",
  "vegetables, melons and root/tuber crops" = "#7A9E3A"
)

lev <- function(x) sort(levels(x))
crop_groups <- setdiff(lev(data_type$crop_group), c("Abandoned", "Pasture"))
map_groups  <- sort(setdiff(unique(map_lookup$crop_group), "all"))

multi <- function(id, label, choices) {
  selectizeInput(id, label, choices = c("All", choices), selected = "All",
                 multiple = TRUE, options = list(plugins = list("remove_button")))
}

# UI --------------------------------------------------------------------------
explorer <- layout_sidebar(
  sidebar = sidebar(
    width = 300,
    h5("Map"),
    selectInput("map_landuse",   "Land use",   c("All", "Cropland", "Plantation", "Pasture")),
    selectInput("map_intensity", "Intensity",  c("All", "Low", "Medium", "High")),
    selectInput("map_crop_group","Crop group", c("All", map_groups)),
    hr(),
    h5("Time series"),
    multi("intensity",  "Intensity",  lvl_intensity),
    multi("region",     "Region",     intersect(lvl_region, lev(data_type$country_group))),
    multi("country",    "Country",    lev(data_type$country)),
    multi("landuse",    "Land use",   intersect(lvl_landuse, lev(data_type$LU_type))),
    multi("crop_group", "Crop group", crop_groups),
    multi("crop_type",  "Crop type",  setdiff(lev(data_type$crop_type), c("Abandoned", "Pasture"))),
    selectInput("value_type", "Value",
                c("Total impact", "Absolute change since start year", "Relative change since start year (%)")),
    sliderInput("year_range", "Years", min(data_type$year), max(data_type$year),
                value = range(data_type$year), sep = "", step = 1)
  ),
  card(card_header(textOutput("map_title", inline = TRUE)), uiOutput("impact_map")),
  layout_columns(
    col_widths = c(6, 6),
    card(plotlyOutput("plot_intensity", height = 300)),
    card(plotlyOutput("plot_landuse",   height = 300)),
    card(plotlyOutput("plot_region",    height = 300)),
    card(plotlyOutput("plot_croptype",  height = 300))
  )
)

ui <- page_navbar(
  id = "nav",
  title = "Farming & Biodiversity 2000–2024",
  theme = bs_theme(preset = "minty"),
  fillable = FALSE,
  nav_panel("Explorer", explorer),
  nav_spacer(),
  nav_item(tags$a("← Start / About", href = START_URL, target = "_top"))
)

# Server ------------------------------------------------------------------------
server <- function(input, output, session) {

  # ---- dependent pickers -----------------------------------------------------
  observeEvent(input$region, ignoreInit = TRUE, {
    ch <- if ("All" %in% input$region) lev(data_type$country) else
      sort(unique(as.character(data_type$country[data_type$country_group %in% input$region])))
    updateSelectizeInput(session, "country", choices = c("All", ch), selected = "All")
  })
  observeEvent(input$crop_group, ignoreInit = TRUE, {
    ch <- if ("All" %in% input$crop_group) setdiff(lev(data_type$crop_type), c("Abandoned", "Pasture")) else
      sort(unique(as.character(data_type$crop_type[data_type$crop_group %in% input$crop_group])))
    updateSelectizeInput(session, "crop_type", choices = c("All", ch), selected = "All")
  })

  # ---- time series -----------------------------------------------------------
  keep <- function(x, sel) if (is.null(sel) || "All" %in% sel) TRUE else x %in% sel

  filtered <- reactive({
    d <- data_type
    yr <- input$year_range
    d[keep(d$country_group, input$region) & keep(d$country, input$country) &
      keep(d$intensity, input$intensity) & keep(d$LU_type, input$landuse) &
      keep(d$crop_group, input$crop_group) & keep(d$crop_type, input$crop_type) &
      d$year >= yr[1] & d$year <= yr[2], , drop = FALSE]
  }) |> debounce(300)

  group_plot <- function(var, title, levels = NULL) {
    renderPlotly({
      d <- filtered()
      validate(need(nrow(d) > 0, "No data for this selection."))
      s <- d |>
        group_by(g = as.character(.data[[var]]), year) |>
        summarise(impact = sum(impact, na.rm = TRUE), .groups = "drop") |>
        group_by(g) |>
        mutate(base = impact[year == min(year)][1],
               abs  = impact - coalesce(base, 0),
               rel  = ifelse(is.na(base) | base == 0, NA, (impact / base - 1) * 100)) |>
        ungroup()
      lv <- if (is.null(levels)) sort(unique(s$g)) else intersect(levels, unique(s$g))
      s$g <- factor(s$g, levels = lv)
      y <- switch(input$value_type, "Total impact" = ~impact,
                  "Absolute change since start year" = ~abs,
                  "Relative change since start year (%)" = ~rel)
      pal <- cols[lv]; pal[is.na(pal)] <- "#999999"; names(pal) <- lv
      p <- if (input$value_type == "Relative change since start year (%)") {
        plot_ly(s, x = ~year, y = y, color = ~g, colors = pal,
                type = "scatter", mode = "lines")
      } else {
        plot_ly(s, x = ~year, y = y, color = ~g, colors = pal, type = "bar") |>
          layout(barmode = "relative")
      }
      p |>
        layout(title = list(text = title, x = 0.02),
               xaxis = list(title = ""),
               yaxis = list(title = input$value_type, exponentformat = "e"),
               legend = list(font = list(size = 10))) |>
        config(displaylogo = FALSE)
    })
  }
  output$plot_intensity <- group_plot("intensity",     "By intensity", lvl_intensity)
  output$plot_landuse   <- group_plot("LU_type",       "By land use",  lvl_landuse)
  output$plot_region    <- group_plot("country_group", "By region",    lvl_region)
  output$plot_croptype  <- group_plot("crop_group",    "By crop group")

  # ---- map (pre-rendered PNG) -----------------------------------------------
  map_sel <- reactive({
    map_lookup |>
      filter(landuse    == tolower(input$map_landuse),
             crop_group == ifelse(input$map_crop_group == "All", "all", input$map_crop_group),
             intensity  == tolower(input$map_intensity))
  })
  output$map_title <- renderText({
    paste0("Change in biodiversity impact 2000-2024 | Land use: ", input$map_landuse,
           " | Intensity: ", input$map_intensity, " | Crop group: ", input$map_crop_group)
  })
  output$impact_map <- renderUI({
    m <- map_sel()
    if (nrow(m) == 0) {
      return(div(class = "alert alert-warning",
                 "No map for this combination. Crop-group maps exist for cropland and ",
                 "plantations only – set 'Land use' to All, Cropland or Plantation."))
    }
    tags$img(src = paste0(MAP_BASE, m$png[1]), style = "width:100%; height:auto;",
             alt = "Map of change in biodiversity impact 2000-2024", loading = "lazy")
  })
}

shinyApp(ui, server)
