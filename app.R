# ============================================================
# Code Through Project: Languages Spoken in the United States
# Author: Rahul Chilukuri
# Data Source: American Community Survey (ACS) via tidycensus
# ============================================================

library(shiny)
library(tidyverse)
library(tidycensus)
library(sf)
library(tigris)
library(leaflet)
library(ggplot2)
library(scales)
library(plotly)
library(RColorBrewer)

options(tigris_use_cache = TRUE)

# ─────────────────────────────────────────────────────────────
# SECTION 1: ACS VARIABLE MAPPING
# ─────────────────────────────────────────────────────────────
# CRITICAL: The ACS B16001 table was restructured in 2016.
# Variable codes shifted meaning between years, so we maintain
# two separate lookup vectors and select by year.

language_vars_pre2016 <- c(
  "Spanish"      = "B16001_003",
  "French/Cajun" = "B16001_006",
  "Italian"      = "B16001_012",
  "Portuguese"   = "B16001_015",
  "German"       = "B16001_018",
  "Polish"       = "B16001_036",
  "Russian"      = "B16001_033",
  "Chinese"      = "B16001_066",
  "Korean"       = "B16001_072",
  "Vietnamese"   = "B16001_087",
  "Tagalog"      = "B16001_093",
  "Hindi"        = "B16001_054",
  "Arabic"       = "B16001_108"
)

language_vars_post2016 <- c(
  "Spanish"      = "B16001_003",
  "French/Cajun" = "B16001_006",
  "Italian"      = "B16001_012",
  "Portuguese"   = "B16001_015",
  "German"       = "B16001_018",
  "Polish"       = "B16001_030",
  "Russian"      = "B16001_027",
  "Chinese"      = "B16001_075",
  "Korean"       = "B16001_081",
  "Vietnamese"   = "B16001_087",
  "Tagalog"      = "B16001_099",
  "Hindi"        = "B16001_048",
  "Arabic"       = "B16001_105"
)

get_vars_for_year <- function(year) {
  if (year < 2017) language_vars_pre2016 else language_vars_post2016
}

language_choices <- names(language_vars_post2016)
available_years  <- c(2009, 2011, 2013, 2015, 2017, 2019, 2021, 2022)

# ─────────────────────────────────────────────────────────────
# SECTION 2: DATA FETCHING FUNCTIONS
# ─────────────────────────────────────────────────────────────

fetch_national_year <- function(year) {
  message("Fetching national data for year: ", year)
  vars <- get_vars_for_year(year)
  tryCatch({
    get_acs(geography = "us", variables = vars, year = year, survey = "acs5") %>%
      mutate(year = year)
  }, error = function(e) {
    message("Error fetching year ", year, ": ", e$message); NULL
  })
}

fetch_state_year <- function(lang_name, year) {
  vars     <- get_vars_for_year(year)
  lang_var <- vars[[lang_name]]
  message("Fetching state data: ", lang_name, " (", lang_var, ") for ", year)
  get_acs(
    geography = "state",
    variables = setNames(lang_var, lang_name),
    year = year, survey = "acs5", geometry = FALSE
  ) %>% mutate(year = year, language = lang_name)
}

# ─────────────────────────────────────────────────────────────
# SECTION 3: LOAD DATA AT STARTUP
# ─────────────────────────────────────────────────────────────

ts_data_raw <- map_dfr(available_years, fetch_national_year)

ts_data <- ts_data_raw %>%
  rename(language = variable) %>%
  filter(!is.na(language), !is.na(estimate)) %>%
  select(language, estimate, moe, year)

message("Languages loaded: ", paste(sort(unique(ts_data$language)), collapse = ", "))

state_shapes <- states(cb = TRUE, resolution = "20m", year = 2022) %>%
  filter(!STUSPS %in% c("PR", "GU", "VI", "AS", "MP")) %>%
  st_transform(crs = 4326)

# ─────────────────────────────────────────────────────────────
# SECTION 4: UI  —  Editorial / Data-Journalism Aesthetic
# ─────────────────────────────────────────────────────────────
# Design direction: NYT/Economist-inspired. Warm parchment canvas,
# ink-dark typography, Playfair Display serif headlines, precise
# spacing, hairline rule dividers, and restrained color use.
# Every pixel has a reason.

ui <- fluidPage(
  tags$head(
    # Google Fonts: Playfair Display (editorial serif) + Lato (clean body)
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(rel = "stylesheet",
      href = "https://fonts.googleapis.com/css2?family=Playfair+Display:ital,wght@0,400;0,600;0,700;1,400&family=Lato:wght@300;400;700&family=Lato+Mono&display=swap"),

    tags$style(HTML("

      /* ── CSS Custom Properties ─────────────────────────── */
      :root {
        --ink:        #1c1917;
        --ink-mid:    #44403c;
        --ink-muted:  #78716c;
        --ink-faint:  #a8a29e;
        --rule:       #e7e5e4;
        --canvas:     #faf9f7;
        --canvas-warm:#f5f0e8;
        --white:      #ffffff;
        --accent:     #b45309;       /* warm amber — used sparingly */
        --accent-lt:  #fef3c7;
        --serif:      'Playfair Display', Georgia, serif;
        --sans:       'Lato', sans-serif;
        --mono:       'Lato Mono', monospace;
        --radius:     4px;
        --shadow-sm:  0 1px 4px rgba(0,0,0,0.06);
        --shadow-md:  0 4px 20px rgba(0,0,0,0.08);
      }

      /* ── Base ──────────────────────────────────────────── */
      *, *::before, *::after { box-sizing: border-box; }

      html, body {
        margin: 0; padding: 0;
        background: var(--canvas);
        color: var(--ink);
        font-family: var(--sans);
        font-size: 15px;
        line-height: 1.6;
        -webkit-font-smoothing: antialiased;
      }

      /* ── Masthead ──────────────────────────────────────── */
      .masthead {
        background: var(--ink);
        padding: 0;
        border-bottom: 3px solid var(--accent);
      }
      .masthead-inner {
        max-width: 1200px;
        margin: 0 auto;
        padding: 32px 40px 28px;
        display: flex;
        align-items: flex-end;
        justify-content: space-between;
        gap: 24px;
      }
      .masthead-left { flex: 1; }
      .masthead-eyebrow {
        font-family: var(--mono);
        font-size: 10px;
        letter-spacing: 2.5px;
        text-transform: uppercase;
        color: var(--accent);
        margin: 0 0 8px;
      }
      .masthead-title {
        font-family: var(--serif);
        font-size: 2.2rem;
        font-weight: 700;
        color: var(--white);
        margin: 0 0 6px;
        line-height: 1.15;
        letter-spacing: -0.3px;
      }
      .masthead-sub {
        font-family: var(--sans);
        font-size: 0.82rem;
        font-weight: 300;
        color: var(--ink-faint);
        margin: 0;
        letter-spacing: 0.2px;
      }
      .masthead-right {
        font-family: var(--mono);
        font-size: 0.7rem;
        color: var(--ink-faint);
        text-align: right;
        line-height: 1.8;
        white-space: nowrap;
      }

      /* ── Page Body ─────────────────────────────────────── */
      .page-body {
        max-width: 1200px;
        margin: 0 auto;
        padding: 28px 40px 48px;
      }

      /* ── Stat Bar ──────────────────────────────────────── */
      .stat-bar {
        display: flex;
        gap: 0;
        margin-bottom: 28px;
        border: 1px solid var(--rule);
        border-radius: var(--radius);
        background: var(--white);
        overflow: hidden;
        box-shadow: var(--shadow-sm);
      }
      .stat-item {
        flex: 1;
        padding: 18px 24px;
        border-right: 1px solid var(--rule);
        position: relative;
      }
      .stat-item:last-child { border-right: none; }
      .stat-item::before {
        content: '';
        position: absolute;
        top: 0; left: 0; right: 0;
        height: 3px;
        background: var(--accent);
      }
      .stat-label {
        font-family: var(--mono);
        font-size: 9px;
        letter-spacing: 2px;
        text-transform: uppercase;
        color: var(--ink-faint);
        margin-bottom: 4px;
      }
      .stat-value {
        font-family: var(--serif);
        font-size: 1.5rem;
        font-weight: 600;
        color: var(--ink);
        line-height: 1;
      }
      .stat-desc {
        font-size: 0.72rem;
        color: var(--ink-muted);
        margin-top: 3px;
      }

      /* ── Tab Navigation ────────────────────────────────── */
      .nav-tabs {
        border-bottom: 2px solid var(--ink) !important;
        margin-bottom: 0 !important;
      }
      .nav-tabs > li > a {
        font-family: var(--mono) !important;
        font-size: 0.72rem !important;
        letter-spacing: 1.8px !important;
        text-transform: uppercase !important;
        color: var(--ink-muted) !important;
        border: none !important;
        border-bottom: 3px solid transparent !important;
        border-radius: 0 !important;
        padding: 12px 20px 10px !important;
        margin-bottom: -2px !important;
        background: transparent !important;
        transition: color 0.15s, border-color 0.15s;
      }
      .nav-tabs > li > a:hover {
        color: var(--ink) !important;
        background: transparent !important;
        border-color: transparent !important;
      }
      .nav-tabs > li.active > a,
      .nav-tabs > li.active > a:hover,
      .nav-tabs > li.active > a:focus {
        color: var(--ink) !important;
        font-weight: 700 !important;
        border-bottom: 3px solid var(--accent) !important;
        background: transparent !important;
      }
      .tab-content { padding-top: 28px; }

      /* ── Section Header ────────────────────────────────── */
      .section-head {
        display: flex;
        align-items: baseline;
        gap: 16px;
        margin-bottom: 16px;
        padding-bottom: 10px;
        border-bottom: 1px solid var(--rule);
      }
      .section-title {
        font-family: var(--serif);
        font-size: 1.05rem;
        font-weight: 600;
        color: var(--ink);
        margin: 0;
      }
      .section-meta {
        font-family: var(--mono);
        font-size: 0.68rem;
        letter-spacing: 1.5px;
        text-transform: uppercase;
        color: var(--ink-faint);
      }

      /* ── Cards ─────────────────────────────────────────── */
      .card {
        background: var(--white);
        border: 1px solid var(--rule);
        border-radius: var(--radius);
        padding: 24px 28px;
        margin-bottom: 20px;
        box-shadow: var(--shadow-sm);
      }
      .card-flush {
        padding: 0;
        overflow: hidden;
      }
      .card-flush .leaflet-container {
        border-radius: 0 0 var(--radius) var(--radius);
      }

      /* ── Filter Panel ──────────────────────────────────── */
      .filter-panel {
        background: var(--canvas-warm);
        border: 1px solid var(--rule);
        border-radius: var(--radius);
        padding: 20px 24px;
        margin-bottom: 20px;
      }
      .filter-label {
        font-family: var(--mono);
        font-size: 0.68rem;
        letter-spacing: 2px;
        text-transform: uppercase;
        color: var(--ink-faint);
        margin-bottom: 14px;
        padding-bottom: 8px;
        border-bottom: 1px solid var(--rule);
      }

      /* ── Form Controls ─────────────────────────────────── */
      .control-label {
        font-family: var(--sans) !important;
        font-size: 0.8rem !important;
        font-weight: 700 !important;
        letter-spacing: 0.3px !important;
        color: var(--ink-mid) !important;
        text-transform: none !important;
        margin-bottom: 8px !important;
      }
      .form-control, .selectize-input {
        border: 1px solid #d6d3d1 !important;
        border-radius: var(--radius) !important;
        font-family: var(--sans) !important;
        font-size: 0.85rem !important;
        color: var(--ink) !important;
        background: var(--white) !important;
        box-shadow: none !important;
        transition: border-color 0.15s !important;
      }
      .form-control:focus, .selectize-input.focus {
        border-color: var(--accent) !important;
        outline: none !important;
        box-shadow: 0 0 0 3px rgba(180,83,9,0.1) !important;
      }
      /* Checkboxes */
      .checkbox label, .radio label {
        font-family: var(--sans);
        font-size: 0.85rem;
        color: var(--ink-mid);
        padding-left: 6px;
      }
      input[type='checkbox'], input[type='radio'] {
        accent-color: var(--accent);
      }
      /* Selectize dropdown */
      .selectize-dropdown {
        border: 1px solid #d6d3d1 !important;
        border-radius: var(--radius) !important;
        box-shadow: var(--shadow-md) !important;
        font-family: var(--sans) !important;
        font-size: 0.85rem !important;
      }
      .selectize-dropdown .option:hover,
      .selectize-dropdown .option.active {
        background: var(--accent-lt) !important;
        color: var(--ink) !important;
      }

      /* ── Map title ─────────────────────────────────────── */
      .map-title-bar {
        padding: 14px 24px;
        border-bottom: 1px solid var(--rule);
        display: flex;
        align-items: center;
        gap: 12px;
        background: var(--white);
      }
      .map-title-dot {
        width: 8px; height: 8px;
        border-radius: 50%;
        background: var(--accent);
        flex-shrink: 0;
      }
      .map-title-text {
        font-family: var(--serif);
        font-size: 0.95rem;
        font-weight: 600;
        color: var(--ink);
      }

      /* ── About Tab ─────────────────────────────────────── */
      .about-grid {
        display: grid;
        grid-template-columns: 2fr 1fr;
        gap: 20px;
      }
      .about-card {
        background: var(--white);
        border: 1px solid var(--rule);
        border-radius: var(--radius);
        padding: 28px 32px;
        box-shadow: var(--shadow-sm);
      }
      .about-card h3 {
        font-family: var(--serif);
        font-size: 1rem;
        font-weight: 600;
        color: var(--ink);
        margin: 0 0 10px;
        padding-bottom: 8px;
        border-bottom: 1px solid var(--rule);
      }
      .about-card h3:not(:first-child) { margin-top: 22px; }
      .about-card p, .about-card li {
        font-size: 0.86rem;
        color: var(--ink-mid);
        line-height: 1.7;
      }
      .about-card ul { padding-left: 18px; }
      .about-card code {
        font-family: var(--mono);
        font-size: 0.78rem;
        background: var(--canvas-warm);
        border: 1px solid var(--rule);
        border-radius: 3px;
        padding: 1px 5px;
        color: var(--accent);
      }
      .pkg-list {
        display: flex;
        flex-wrap: wrap;
        gap: 6px;
        margin-top: 10px;
      }
      .pkg-tag {
        font-family: var(--mono);
        font-size: 0.72rem;
        background: var(--canvas-warm);
        border: 1px solid var(--rule);
        border-radius: 3px;
        padding: 3px 8px;
        color: var(--ink-mid);
      }

      /* ── Leaflet Legend Polish ──────────────────────────── */
      .leaflet-control.legend {
        background: var(--white) !important;
        border: 1px solid var(--rule) !important;
        border-radius: var(--radius) !important;
        box-shadow: var(--shadow-md) !important;
        font-family: var(--sans) !important;
        font-size: 0.75rem !important;
        padding: 10px 14px !important;
        color: var(--ink-mid) !important;
      }

      /* ── Responsive tweak ──────────────────────────────── */
      @media (max-width: 768px) {
        .masthead-inner { flex-direction: column; align-items: flex-start; }
        .masthead-right { display: none; }
        .page-body { padding: 16px 20px 32px; }
        .stat-bar { flex-direction: column; }
        .stat-item { border-right: none; border-bottom: 1px solid var(--rule); }
        .about-grid { grid-template-columns: 1fr; }
      }
    "))
  ),

  # ── Masthead ────────────────────────────────────────────────
  div(class = "masthead",
    div(class = "masthead-inner",
      div(class = "masthead-left",
        p(class = "masthead-eyebrow", "American Community Survey · U.S. Census Bureau"),
        h1(class = "masthead-title", "Languages of the United States"),
        p(class = "masthead-sub",
          "How the languages spoken at home have shifted over time and vary across states")
      ),
      div(class = "masthead-right",
        "ACS 5-Year Estimates", tags$br(),
        "Table B16001", tags$br(),
        "2009 — 2022"
      )
    )
  ),

  # ── Page Body ───────────────────────────────────────────────
  div(class = "page-body",

    # Stat bar
    uiOutput("summary_stats"),

    # Tab navigation
    tabsetPanel(id = "main_tabs",

      # ── TAB 1: Time Series ──────────────────────────────────
      tabPanel("Time Series",

        div(class = "filter-panel",
          div(class = "filter-label", "Chart Controls"),
          fluidRow(
            column(7,
              checkboxGroupInput(
                "ts_languages",
                label    = "Languages to display",
                choices  = sort(unique(ts_data$language)),
                selected = c("Spanish", "Chinese", "Vietnamese", "Arabic", "Tagalog")
              )
            ),
            column(5,
              radioButtons(
                "ts_scale",
                label    = "Y-axis scale",
                choices  = c(
                  "Linear"                         = "linear",
                  "Logarithmic (for comparison)"   = "log"
                ),
                selected = "linear"
              )
            )
          )
        ),

        div(class = "card",
          div(class = "section-head",
            h2(class = "section-title",
               "Growth of Non-English Language Communities"),
            span(class = "section-meta", "2009 – 2022 · Speakers age 5+")
          ),
          plotlyOutput("ts_plot", height = "480px")
        )
      ),

      # ── TAB 2: Geographic Map ───────────────────────────────
      tabPanel("Geographic Map",

        div(class = "filter-panel",
          div(class = "filter-label", "Map Controls"),
          fluidRow(
            column(4,
              selectInput("map_language", "Language",
                choices = language_choices, selected = "Spanish")
            ),
            column(4,
              selectInput("map_year", "Survey Year",
                choices = available_years, selected = 2022)
            ),
            column(4,
              radioButtons("map_metric", "Measure",
                choices = c(
                  "Total speakers"     = "raw",
                  "% of state population" = "pct"
                ),
                selected = "raw"
              )
            )
          )
        ),

        div(class = "card card-flush",
          div(class = "map-title-bar",
            div(class = "map-title-dot"),
            div(class = "map-title-text", textOutput("map_title_label"))
          ),
          leafletOutput("choropleth_map", height = "520px")
        )
      ),

      # ── TAB 3: About ────────────────────────────────────────
      tabPanel("About & Methods",

        div(class = "about-grid",

          # Main column
          div(class = "about-card",
            h3("About This Project"),
            p("This dashboard examines how languages spoken at home in the
               United States have evolved from 2009 to 2022 and how they
               differ across states. It draws on the American Community Survey
               (ACS) 5-year estimates — the most reliable sub-national
               language data available in the U.S."),

            h3("Data Source"),
            p("All figures are retrieved via the ", tags$code("tidycensus"),
              " R package from U.S. Census Bureau ACS Table B16001:
               \"Language Spoken at Home by Ability to Speak English
               for the Population 5 Years and Over.\""),

            h3("Methodology Notes"),
            tags$ul(
              tags$li("ACS 5-year estimates pool five years of survey responses,
                       providing reliable estimates for small geographies and
                       less-common languages."),
              tags$li(tags$strong("Important:"), " ACS Table B16001 was restructured
                       in 2016, causing variable codes to shift meaning across years.
                       This dashboard uses year-specific code lookups to ensure
                       accurate, consistent comparisons across the full time range."),
              tags$li("Estimates include all residents age 5+ who report speaking
                       that language at home, regardless of English proficiency."),
              tags$li("The \"% of state population\" metric divides the language
                       group estimate by total state population (ACS B01001_001)."),
              tags$li("Shaded ribbons on the time series represent ±1 margin of
                       error (MOE), reflecting sampling uncertainty.")
            )
          ),

          # Side column
          div(
            div(class = "about-card",
              h3("R Packages Used"),
              div(class = "pkg-list",
                lapply(
                  c("shiny","tidyverse","tidycensus","sf","tigris",
                    "leaflet","ggplot2","plotly","scales","RColorBrewer"),
                  function(pkg) div(class = "pkg-tag", pkg)
                )
              )
            ),
            tags$br(),
            div(class = "about-card",
              h3("Variable Codes"),
              p("The app uses parent-level B16001 codes (e.g. the total
                 for a language group, not sub-rows for English proficiency).
                 Pre-2016 and post-2016 schemas are handled separately to
                 avoid cross-year contamination.")
            )
          )
        )
      )
    )
  )
)

# ─────────────────────────────────────────────────────────────
# SECTION 5: SERVER  (logic unchanged from previous version)
# ─────────────────────────────────────────────────────────────

server <- function(input, output, session) {

  # ── 5a. Stat bar ────────────────────────────────────────────
  output$summary_stats <- renderUI({
    total_2022 <- ts_data %>%
      filter(year == 2022) %>%
      summarise(total = sum(estimate, na.rm = TRUE)) %>%
      pull(total)

    top_lang <- ts_data %>%
      filter(year == 2022) %>%
      slice_max(estimate, n = 1) %>%
      pull(language)

    div(class = "stat-bar",
      div(class = "stat-item",
        div(class = "stat-label", "Non-English Speakers"),
        div(class = "stat-value", comma(total_2022)),
        div(class = "stat-desc",  "tracked across 13 languages, 2022")
      ),
      div(class = "stat-item",
        div(class = "stat-label", "Languages Tracked"),
        div(class = "stat-value", length(language_choices)),
        div(class = "stat-desc",  "from ACS Table B16001")
      ),
      div(class = "stat-item",
        div(class = "stat-label", "Survey Period"),
        div(class = "stat-value", "14 yrs"),
        div(class = "stat-desc",  "2009 to 2022, 8 survey waves")
      ),
      div(class = "stat-item",
        div(class = "stat-label", "Largest Group (2022)"),
        div(class = "stat-value", top_lang),
        div(class = "stat-desc",  "by estimated speakers")
      )
    )
  })

  # ── 5b. Time-series plot ────────────────────────────────────
  output$ts_plot <- renderPlotly({
    req(input$ts_languages)

    plot_data <- ts_data %>%
      filter(language %in% input$ts_languages) %>%
      arrange(language, year)

    validate(need(nrow(plot_data) > 0, "Select at least one language above."))

    n_langs <- length(input$ts_languages)
    # Rich, editorial color palette — warm and distinct
    pal <- colorRampPalette(c(
      "#b45309","#0369a1","#15803d","#7c3aed","#be123c",
      "#0891b2","#a16207","#4f46e5","#047857","#c2410c"
    ))(n_langs)

    p <- ggplot(plot_data,
                aes(x = year, y = estimate, color = language, group = language)) +
      # MOE ribbon
      geom_ribbon(
        aes(ymin = estimate - moe, ymax = estimate + moe, fill = language),
        alpha = 0.08, color = NA
      ) +
      geom_line(linewidth = 1.0) +
      geom_point(size = 2.5, shape = 21, fill = "white", stroke = 1.4) +
      scale_color_manual(values = pal) +
      scale_fill_manual(values  = pal) +
      scale_x_continuous(breaks = available_years, minor_breaks = NULL) +
      labs(
        x       = NULL,
        y       = "Estimated speakers (age 5+)",
        color   = NULL, fill = NULL,
        caption = "American Community Survey 5-Year Estimates, Table B16001\nShaded band = \u00b11 margin of error (MOE)"
      ) +
      theme_minimal(base_family = "sans", base_size = 13) +
      theme(
        panel.grid.minor   = element_blank(),
        panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(color = "#f0eeec", linewidth = 0.6),
        plot.background    = element_rect(fill = "white", color = NA),
        panel.background   = element_rect(fill = "white", color = NA),
        legend.position    = "bottom",
        legend.text        = element_text(size = 10, color = "#44403c"),
        legend.key.width   = unit(1.6, "lines"),
        axis.text          = element_text(size = 9.5, color = "#78716c"),
        axis.title.y       = element_text(size = 10, color = "#44403c", margin = margin(r = 10)),
        plot.caption       = element_text(size = 8, color = "#a8a29e", margin = margin(t = 12)),
        plot.margin        = margin(8, 8, 8, 8)
      )

    if (input$ts_scale == "log") {
      p <- p +
        scale_y_log10(labels = label_number(scale_cut = cut_short_scale())) +
        labs(y = "Estimated speakers — log scale")
    } else {
      p <- p +
        scale_y_continuous(labels = label_number(scale_cut = cut_short_scale()))
    }

    ggplotly(p, tooltip = c("x", "y", "colour")) %>%
      layout(
        legend = list(orientation = "h", x = 0, y = -0.12, font = list(size = 11)),
        margin = list(t = 10, b = 60)
      ) %>%
      config(displayModeBar = FALSE)
  })

  # ── 5c. Choropleth map ──────────────────────────────────────

  map_data <- reactive({
    req(input$map_language, input$map_year, input$map_metric)
    yr <- as.integer(input$map_year)

    state_lang <- fetch_state_year(input$map_language, yr) %>%
      select(GEOID, NAME, estimate, moe) %>%
      mutate(language = input$map_language)

    if (input$map_metric == "pct") {
      pop <- get_acs(
        geography = "state", variables = "B01001_001",
        year = yr, survey = "acs5"
      ) %>% select(GEOID, pop = estimate)

      state_lang <- state_lang %>%
        left_join(pop, by = "GEOID") %>%
        mutate(map_value = (estimate / pop) * 100)
    } else {
      state_lang <- state_lang %>% mutate(map_value = estimate)
    }

    state_shapes %>% left_join(state_lang, by = "GEOID")
  })

  output$choropleth_map <- renderLeaflet({
    leaflet(options = leafletOptions(zoomControl = TRUE)) %>%
      addProviderTiles(providers$CartoDB.Positron,
        options = tileOptions(opacity = 0.9)) %>%
      setView(lng = -96, lat = 38, zoom = 4)
  })

  observeEvent(map_data(), {
    df <- map_data()
    req(df, nrow(df) > 0)

    vals         <- df$map_value
    metric_label <- if (input$map_metric == "pct") "% of pop." else "speakers"
    # Use a more refined sequential palette
    pal_fn <- colorNumeric(
      palette = c("#fef9f0","#fde68a","#f59e0b","#b45309","#78350f"),
      domain  = vals, na.color = "#e5e5e5"
    )

    sel_lang   <- input$map_language
    sel_metric <- input$map_metric

    leafletProxy("choropleth_map", data = df) %>%
      clearShapes() %>%
      clearControls() %>%
      addPolygons(
        fillColor    = ~pal_fn(map_value),
        fillOpacity  = 0.78,
        color        = "#ffffff",
        weight       = 1.0,
        smoothFactor = 0.4,
        popup = ~paste0(
          "<div style='font-family:sans-serif;font-size:13px;padding:4px 2px'>",
          "<strong style='font-size:14px;color:#1c1917'>", NAME, "</strong><br/>",
          "<span style='color:#78716c;font-size:11px'>", sel_lang, " speakers</span><br/>",
          "<span style='font-size:15px;font-weight:600;color:#b45309'>",
          ifelse(sel_metric == "pct",
                 paste0(round(map_value, 2), "%"),
                 formatC(map_value, format = "d", big.mark = ",")),
          "</span>",
          ifelse(sel_metric == "pct", " of state population", " estimated speakers"),
          "</div>"
        ),
        highlight = highlightOptions(
          weight = 2.5, color = "#1c1917",
          fillOpacity = 0.92, bringToFront = TRUE
        )
      ) %>%
      addLegend(
        position  = "bottomright",
        pal       = pal_fn,
        values    = vals,
        title     = paste0("<span style='font-family:sans-serif;font-size:11px'>",
                           input$map_language, "<br/><em>", metric_label, "</em></span>"),
        labFormat = if (input$map_metric == "pct")
                      labelFormat(suffix = "%", digits = 1)
                    else
                      labelFormat(big.mark = ","),
        opacity   = 0.9
      )
  })

  output$map_title_label <- renderText({
    paste0(input$map_language, " speakers by state \u2014 ", input$map_year)
  })
}

# ─────────────────────────────────────────────────────────────
# SECTION 6: LAUNCH
# ─────────────────────────────────────────────────────────────
shinyApp(ui = ui, server = server)
