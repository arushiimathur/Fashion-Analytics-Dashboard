
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/

install.packages(c("shiny", "bslib", "ggplot2", "dplyr", "plotly"))

df = read.csv("fashion_boutique_dataset.csv", header = T)

library(shiny)
library(bslib)
library(ggplot2)
library(dplyr)
library(plotly)

# ==========================================
# 1. DATA LOADING & PREPROCESSING
# ==========================================
orig_cols <- names(df)   # original columns (used in the Data & Notes tab)

# Preprocessing steps from Component 1 proposal
df$purchase_date <- as.Date(df$purchase_date, format = "%Y-%m-%d")
df$size[df$size == ""] <- NA
df$is_aug_2025 <- format(df$purchase_date, "%Y-%m") == "2025-08"

# Clean return status column
df$is_returned <- ifelse(tolower(as.character(df$is_returned)) %in% c("true", "yes", "1", "returned"), TRUE, FALSE)

# Helper objects
brands  <- sort(unique(df$brand))
cats    <- sort(unique(df$category))
seasons <- c("Spring", "Summer", "Fall", "Winter")
n_aug   <- sum(df$is_aug_2025, na.rm = TRUE)
pct_aug <- round(100 * n_aug / nrow(df), 1)

ALL_BRANDS <- "All brands"
ALL_PRODUCTS <- "All products"

# ==========================================
# 2. THEME: COLOURS (LIGHT / DARK), PLOT THEME, HELPERS
# ==========================================

# Three-colour palette: muted teal, dusty terracotta and soft ochre
TEAL <- "#4F817C"; CORAL <- "#C17F70"; GOLD <- "#C3A266"
SKY <- TEAL; VIOLET <- CORAL

# Reuse the three core colours consistently across brands and categories
brand_pal <- setNames(rep(c(TEAL, CORAL, GOLD), length.out = length(brands)), brands)
cat_pal <- setNames(rep(c(TEAL, CORAL, GOLD), length.out = length(cats)), cats)
season_pal <- c(Spring = TEAL, Summer = GOLD, Fall = CORAL, Winter = TEAL)

# Colours that change with the light / dark switch (used inside the plots)
mode_cols <- function(dark) {
  if (dark) {
    list(page = "#0d1117", card = "#161b26", grid = "#2a3142", txt = "#cfd6e4", dim = "#8b95a9",
         strip = "#2a3142", strip_txt = "#ffffff", none = "#6b7385", hl_off = "#55494A")
  } else {
    list(page = "#f3f5f9", card = "#ffffff", grid = "#e5e7eb", txt = "#1f2937", dim = "#6b7280",
         strip = "#e5e7eb", strip_txt = "#111827", none = "#9ca3af", hl_off = "#f3d3cb")
  }
}

# Level order / palette for each grouping variable
lv <- function(var) switch(var, brand = brands, category = cats, season = seasons)
pal_for <- function(var) switch(var, brand = brand_pal, category = cat_pal, season = season_pal)
var_label <- c(brand = "Brand", category = "Product type", season = "Season")

theme_dash <- function(cl) {
  theme_minimal(base_size = 11) +
    theme(
      text             = element_text(color = cl$txt),
      axis.text        = element_text(color = cl$dim),
      axis.title       = element_text(color = cl$txt),
      panel.grid.major = element_line(color = cl$grid, linewidth = 0.3),
      panel.grid.minor = element_blank(),
      plot.background  = element_rect(fill = cl$card, color = NA),
      panel.background = element_rect(fill = cl$card, color = NA),
      legend.background = element_rect(fill = cl$card, color = NA),
      legend.text      = element_text(color = cl$txt),
      legend.title     = element_text(color = cl$txt),
      strip.text       = element_text(color = cl$strip_txt, face = "bold"),
      strip.background = element_rect(fill = cl$strip, color = NA)
    )
}

# Convert a ggplot to a clean plotly chart that matches the current mode
as_plotly <- function(p, cl, tooltip = "all") {
  ggplotly(p, tooltip = tooltip) %>%
    config(displayModeBar = FALSE) %>%
    layout(
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor  = "rgba(0,0,0,0)",
      font          = list(color = cl$txt),
      hoverlabel    = list(bgcolor = cl$page, font = list(color = cl$txt))
    )
}

# KPI tile (compact, accent-coloured, value filled in by the server)
kpi <- function(title, output_id, accent) {
  div(
    class = "kpi",
    style = paste0("border-left: 4px solid ", accent, ";"),
    div(class = "kpi-title", title),
    div(class = "kpi-value", style = paste0("color: ", accent, ";"),
        textOutput(output_id, inline = TRUE))
  )
}

# Default plot height (kept small so tabs do not feel crowded)
H <- "280px"

# Single-select dropdown whose menu opens on top of the page (never clipped by its card)
dd <- function(id, label, choices, selected = NULL, width = NULL) {
  selectizeInput(id, label, choices = choices, selected = selected, width = width,
                 options = list(dropdownParent = "body"))
}

# ---- Objects for the Data & Notes tab (all computed from the data) ----
count_missing <- function(x) if (is.character(x)) sum(is.na(x) | x == "") else sum(is.na(x))

var_desc <- c(
  category = "Product type",
  brand = "Fashion brand",
  season = "Season of the product",
  size = "Product size (blank values set to NA)",
  color = "Product colour",
  original_price = "Price before markdown",
  markdown_percentage = "Markdown applied, in %",
  current_price = "Current selling price",
  purchase_date = "Date of purchase (converted to a date)",
  stock_quantity = "Stock quantity",
  customer_rating = "Customer rating",
  is_returned = "Whether the item was returned",
  return_reason = "Reason given for a return"
)

var_tbl <- data.frame(
  Variable = orig_cols,
  Type = vapply(df[orig_cols], function(x) class(x)[1], character(1)),
  Missing = vapply(df[orig_cols], count_missing, numeric(1)),
  Unique = vapply(df[orig_cols], function(x) length(unique(x[!is.na(x)])), numeric(1)),
  stringsAsFactors = FALSE
)
var_tbl$`Missing %` <- round(100 * var_tbl$Missing / nrow(df), 1)
var_tbl$Description <- ifelse(is.na(var_desc[orig_cols]), "", unname(var_desc[orig_cols]))
var_tbl <- var_tbl[, c("Variable", "Type", "Missing", "Missing %", "Unique", "Description")]

aug_dates   <- df$purchase_date[df$is_aug_2025]
n_returned  <- sum(df$is_returned)
n_ret_blank <- sum(df$is_returned & (is.na(df$return_reason) | df$return_reason == ""))
pct_no_md   <- round(100 * mean(df$markdown_percentage == 0, na.rm = TRUE), 1)
pct_no_rate <- round(100 * mean(is.na(df$customer_rating)), 1)

# Project proposal PDF (put it in the app folder, or the same folder as the CSV, to enable the download link)
proposal_path <- Find(file.exists, c(
  "Component1.pdf", "Component1_1.pdf",
  "~/Documents/CMI/Coursework/Visualisation-Sem1/Project work/Component1.pdf"
))

# Season vs purchase date check (used in the notes)
date_counts         <- table(df$purchase_date)
spike_day           <- as.Date(names(which.max(date_counts)))
seasons_outside_aug <- sort(unique(df$season[!df$is_aug_2025]))

# ==========================================
# 3. USER INTERFACE (UI)
# ==========================================
app_css <- "
  /* ---------- Colour variables for light and dark mode ---------- */
  :root {
    --page-bg: #f3f5f9; --card-bg: #ffffff; --card-border: #dfe3ea;
    --txt: #1f2937; --txt-dim: #6b7280; --input-bg: #ffffff;
    --hdr-bg: linear-gradient(120deg, #e8f0ee 0%, #edf0f1 55%, #f1ece8 100%); --hdr-txt: #1f2937;
    --shadow: 0 2px 10px rgba(15,23,42,0.07); --tab-active: #4F817C; --stripe: rgba(0,0,0,0.035);
  }
  html[data-bs-theme='dark'] {
    --page-bg: #0d1117; --card-bg: #161b26; --card-border: #232a3a;
    --txt: #cfd6e4; --txt-dim: #8b95a9; --input-bg: #0f141d;
    --hdr-bg: linear-gradient(120deg, #203b39 0%, #26363a 55%, #3a302d 100%); --hdr-txt: #ffffff;
    --shadow: 0 2px 10px rgba(0,0,0,0.30); --tab-active: #78A9A1; --stripe: rgba(255,255,255,0.035);
  }

  body { background-color: var(--page-bg) !important; color: var(--txt); }
  .container-fluid { max-width: 1400px; }

  /* Header with the light/dark switch */
  .dash-header { display: flex; justify-content: space-between; align-items: center;
                 padding: 14px 20px; margin: 12px 0 14px 0; border-radius: 14px;
                 background: var(--hdr-bg); border: 1px solid var(--card-border); }
  .dash-header h3 { margin: 0; font-weight: 700; color: var(--hdr-txt); letter-spacing: 0.3px; }
  .dash-header p  { margin: 2px 0 0 0; color: var(--txt-dim); font-size: 0.85rem; }
  .theme-control .form-check {
    display: inline-flex; align-items: center; gap: 8px; margin: 0;
    padding: 6px 12px; border-radius: 999px;
    background: var(--card-bg); border: 1px solid var(--card-border);
    box-shadow: var(--shadow);
  }
  .theme-control .form-check-input {
    width: 2.4em; height: 1.25em; margin: 0; cursor: pointer;
    background-color: var(--input-bg); border-color: var(--card-border);
  }
  .theme-control .form-check-input:checked {
    background-color: var(--tab-active); border-color: var(--tab-active);
  }
  .theme-control .form-check-label {
    font-size: 0.82rem; font-weight: 600; color: var(--hdr-txt) !important; cursor: pointer;
  }

  /* KPI tiles */
  .kpi { background: var(--card-bg); border: 1px solid var(--card-border); border-radius: 12px;
         padding: 8px 14px; box-shadow: var(--shadow); }
  .kpi-title { font-size: 0.75rem; text-transform: uppercase; letter-spacing: 0.8px; color: var(--txt-dim); }
  .kpi-value { font-size: 1.35rem; font-weight: 700; line-height: 1.25; }
  .scope-note { color: var(--txt-dim); font-size: 0.85rem; margin: 2px 0 6px 2px; }

  /* Cards */
  .card { background-color: var(--card-bg); border: 1px solid var(--card-border);
          border-radius: 14px; color: var(--txt); }
  .card-header { background: transparent; border-bottom: 1px solid var(--card-border); color: var(--txt);
                 font-size: 0.9rem; font-weight: 600; padding: 0.45rem 0.8rem; }
  .control-card .card-body { padding: 0.6rem 0.9rem; }
  .control-card .form-group, .control-card .shiny-input-container { margin-bottom: 0; }

  /* Dropdown menus must overlap neighbouring cards instead of being clipped */
  .card, .card-body, .tab-content, .tab-pane, .bslib-grid { overflow: visible !important; }
  .control-card { position: relative; z-index: 20; }
  .selectize-dropdown { z-index: 5000 !important; }

  /* Form controls follow the mode */
  .selectize-input, .selectize-control.single .selectize-input.input-active {
    background: var(--input-bg) !important; color: var(--txt) !important;
    border-color: var(--card-border) !important; box-shadow: none !important; }
  .selectize-input > input, .selectize-input .item { color: var(--txt) !important; }
  .selectize-control.multi .selectize-input > div { background: var(--tab-active) !important; color: #0d1117 !important; }
  .selectize-dropdown { background: var(--card-bg) !important; color: var(--txt) !important;
                        border-color: var(--card-border) !important; }
  .selectize-dropdown .active { background: var(--tab-active) !important; color: #0d1117 !important; }
  label, .control-label, .form-check-label { color: var(--txt); }

  /* Tabs */
  .nav-tabs { border-bottom: 1px solid var(--card-border); }
  .nav-tabs .nav-link { color: var(--txt-dim); border: none; font-weight: 600; background: transparent; }
  .nav-tabs .nav-link:hover { color: var(--txt); }
  .nav-tabs .nav-link.active { color: var(--tab-active); background: transparent;
                               border: none; border-bottom: 3px solid var(--tab-active); }

  /* Notes tab and tables */
  .notes-list { padding-left: 1.2rem; margin-bottom: 0; }
  .notes-list li { margin-bottom: 0.4rem; color: var(--txt); }
  .shiny-table, .table { --bs-table-color: var(--txt); --bs-table-bg: transparent;
                         color: var(--txt); font-size: 0.85rem; }
  .table-striped > tbody > tr:nth-of-type(odd) > * { --bs-table-accent-bg: var(--stripe); color: var(--txt); }
  .table-responsive-wrap { overflow-x: auto !important; }

  /* Misc */
  .help-block, .form-text, .text-muted { color: var(--txt-dim) !important; }
  pre { background: var(--input-bg); color: var(--txt); border: 1px solid var(--card-border); }
  .accordion-item, .accordion-button, .accordion-button:not(.collapsed) {
    background: var(--card-bg); color: var(--txt); }
"

ui <- page_fluid(
  title = "Retail Fashion Analytics Dashboard",
  theme = bs_theme(
    version = 5,
    primary = TEAL,
    secondary = GOLD
  ),
  
  tags$head(
    tags$style(HTML(app_css))
  ),
  
  div(
    class = "dash-header",
    div(
      h3("Retail Fashion Analytics Dashboard"),
      p(paste0(format(nrow(df), big.mark = ","), " transactions  |  ", length(brands), " brands  |  ",
               length(cats), " categories  |  ",
               format(min(df$purchase_date), "%b %Y"), " to ", format(max(df$purchase_date), "%b %Y")))
    ),
    div(
      class = "theme-control",
      input_dark_mode(id = "theme_mode", mode = "dark")
    )
  ),
  
  navset_card_tab(
    
    # ---------------- TAB 1: Sales & Seasonal Trends ----------------
    nav_panel(
      "Sales & Seasonal Trends",
      card(
        class = "control-card", fill = FALSE,
        layout_columns(
          col_widths = c(7, 5),
          radioButtons(
            "period",
            paste0("Period (Aug 2025 holds ", format(n_aug, big.mark = ","),
                   " records, ", pct_aug, "% of the data):"),
            choices = c("Exclude Aug 2025 spike" = "excl", "Full dataset" = "full"),
            selected = "excl", inline = TRUE
          ),
          dd("t1_brand", "Brand:", c(ALL_BRANDS, brands), ALL_BRANDS)
        )
      ),
      
      div(class = "scope-note", textOutput("t1_scope")),
      layout_columns(
        fill = FALSE,
        kpi("Total Transactions", "kpi_txns", TEAL),
        kpi("Total Sales Value", "kpi_sales", GOLD),
        kpi("Avg. Current Price", "kpi_price", SKY),
        kpi("Overall Return Rate", "kpi_return", CORAL)
      ),
      br(),
      
      layout_columns(
        col_widths = c(6, 6),
        card(card_header("Number of Transactions"),
             plotlyOutput("plot_brand_txns", height = H)),
        card(card_header("Cumulative Sales"),
             plotlyOutput("plot_cum_sales", height = H))
      ),
      uiOutput("mix_ui")
    ),
    
    # ---------------- TAB 2: Pricing & Markdowns ----------------
    nav_panel(
      "Pricing & Markdowns",
      card(
        class = "control-card", fill = FALSE,
        layout_columns(
          col_widths = c(4, 4),
          dd("t2_brand", "Brand:", c(ALL_BRANDS, brands), ALL_BRANDS),
          dd("t2_cat", "Product type:", c(ALL_PRODUCTS, cats), ALL_PRODUCTS)
        )
      ),
      layout_columns(
        col_widths = c(6, 6),
        card(card_header("Distribution of Current Prices"),
             plotlyOutput("plot_price_dist", height = H)),
        card(card_header(textOutput("t2_box_title", inline = TRUE)),
             plotlyOutput("plot_price_boxplot", height = H))
      ),
      layout_columns(
        col_widths = c(6, 6),
        card(card_header("Original vs Current Price"),
             plotlyOutput("plot_price_scatter", height = H)),
        card(card_header(textOutput("t2_disc_title", inline = TRUE)),
             plotlyOutput("plot_discount", height = H))
      )
    ),
    
    # ---------------- TAB 3: Ratings & Returns ----------------
    nav_panel(
      "Ratings & Returns",
      card(
        class = "control-card", fill = FALSE,
        selectizeInput(
          "rr_brands",
          "Brand",
          choices = brands, selected = NULL, multiple = TRUE,
          options = list(maxItems = 2, placeholder = "All brands (select up to 2)", dropdownParent = "body"),
          width = "450px"
        )
      ),
      layout_columns(
        col_widths = c(6, 6),
        card(card_header("Return Rate (%)"),
             plotlyOutput("plot_return_rate", height = H)),
        card(card_header("Brand Positioning: Return Rate vs Average Rating (bubble size = transactions)"),
             plotlyOutput("plot_brand_bubble", height = H))
      ),
      layout_columns(
        col_widths = c(6, 6),
        card(card_header("Reasons for Returns"),
             plotlyOutput("plot_return_reasons", height = H)),
        card(card_header("Customer Ratings"),
             plotlyOutput("plot_ratings", height = H))
      )
    ),
    
    # ---------------- TAB 4: Data & Notes ----------------
    nav_panel(
      "Data & Notes",
      layout_columns(
        col_widths = c(6, 6),
        card(
          card_header("About the Data"),
          tags$ul(
            class = "notes-list",
            tags$li(paste0("Retail Fashion Boutique dataset: ", format(nrow(df), big.mark = ","),
                           " transaction records, ", length(orig_cols), " variables, ",
                           length(brands), " brands, ", length(cats), " product categories, ",
                           format(min(df$purchase_date), "%d %b %Y"), " to ",
                           format(max(df$purchase_date), "%d %b %Y"), ".")),
            tags$li("The dataset is synthetic, so patterns should not be read as real-world retail behaviour."),
            tags$li("The dataset does not state a currency; the rupee symbol used in the dashboard is only a display choice."),
            tags$li("One row is treated as one transaction. Sales value is the sum of current price."),
            tags$li("LLMs were used as a supplementary subject-matter expert; all analysis and decisions were reviewed by the author.")
          ),
          br(),
          div(
            class = "d-flex gap-2 flex-wrap",
            downloadButton("dl_data", "Download cleaned dataset (CSV)", class = "btn-sm btn-primary"),
            if (!is.null(proposal_path)) {
              downloadButton("dl_proposal", "Download project proposal (PDF)", class = "btn-sm btn-primary")
            } else {
              helpText("To enable the proposal download, save the PDF as Component1.pdf in the app folder.")
            }
          )
        ),
        card(
          card_header("Data Handling and Quality"),
          tags$ul(
            class = "notes-list",
            tags$li("purchase_date was converted to a date; blank size values were set to NA."),
            tags$li(paste0("Aug 2025 holds ", format(n_aug, big.mark = ","), " of ", format(nrow(df), big.mark = ","),
                           " records (", pct_aug, "%), mostly on one day (", format(spike_day, "%d %b %Y"),
                           "). It is kept in the data but excluded by default on the Sales tab.")),
            tags$li(paste0("Season does not follow the purchase date: outside Aug 2025 every record is '",
                           paste(seasons_outside_aug, collapse = "/"),
                           "', so season comparisons mostly reflect that one day.")),
            tags$li(paste0(pct_no_rate, "% of ratings are missing, and ", n_ret_blank, " of ",
                           format(n_returned, big.mark = ","),
                           " returns have no reason. Missing values are kept and left out of the relevant charts.")),
            tags$li(paste0(pct_no_md, "% of items have no markdown, so discount depth is averaged over marked-down items only."))
          )
        )
      ),
      layout_columns(
        col_widths = c(6, 6),
        card(
          card_header("How the Measures Are Calculated"),
          tags$ul(
            class = "notes-list",
            tags$li("Sales value is the sum of current price; cumulative sales is its running total by purchase date."),
            tags$li("Return rate is the share of transactions flagged as returned."),
            tags$li("Share marked down is the share of items with markdown above 0%; discount depth is the average markdown among those items only."),
            tags$li("Tab 1: the period and brand filters drive the charts and KPI cards together."),
            tags$li("Tab 2: the filters scope all four charts; the price boxplot and discounting chart compare whichever of brand, product type or season is not fixed."),
            tags$li("Tab 3: up to two brands can be compared; groups with few records give noisy rates.")
          )
        ),
        card(
          card_header("Variables"),
          div(class = "table-responsive-wrap", tableOutput("tbl_vars"))
        )
      )
    )
  )
)

# ==========================================
# 4. SERVER LOGIC
# ==========================================
server <- function(input, output, session) {
  
  # Plot colours follow the light / dark toggle
  cols <- reactive({
    mode_cols(is.null(input$theme_mode) || identical(input$theme_mode, "dark"))
  })
  
  # ------------------------------------------------
  # TAB 1: data (period filter, then optional brand filter)
  # ------------------------------------------------
  period_df <- reactive({
    if (identical(input$period, "full")) df else df %>% filter(!is_aug_2025)
  })
  
  brand_selected <- reactive({
    !is.null(input$t1_brand) && input$t1_brand != ALL_BRANDS
  })
  
  t1_df <- reactive({
    d <- period_df()
    if (brand_selected()) d <- d %>% filter(brand == input$t1_brand)
    d
  })
  
  output$t1_scope <- renderText({
    paste0("Showing: ", if (brand_selected()) input$t1_brand else "all brands",
           "  |  ", if (identical(input$period, "full")) "full dataset (Aug 2025 included)" else "Aug 2025 excluded")
  })
  
  # --- KPI tiles (follow brand and period selections) ---
  output$kpi_txns <- renderText(format(nrow(t1_df()), big.mark = ","))
  
  output$kpi_sales <- renderText({
    paste0("₹", format(round(sum(t1_df()$current_price, na.rm = TRUE), 0), big.mark = ","))
  })
  
  output$kpi_price <- renderText({
    val <- mean(t1_df()$current_price, na.rm = TRUE)
    if (is.nan(val)) "₹0.00" else paste0("₹", round(val, 2))
  })
  
  output$kpi_return <- renderText({
    rate <- mean(t1_df()$is_returned, na.rm = TRUE) * 100
    if (is.nan(rate)) "0.0%" else paste0(round(rate, 1), "%")
  })
  
  # --- Bar chart: transactions by brand (general) or by month (single brand) ---
  output$plot_brand_txns <- renderPlotly({
    cl <- cols()
    
    if (!brand_selected()) {
      plot_data <- t1_df() %>%
        count(brand, name = "transactions") %>%
        mutate(tip = paste0(brand, ": ", transactions, " transactions"))
      
      p <- ggplot(plot_data, aes(x = reorder(brand, -transactions), y = transactions,
                                 fill = brand, text = tip)) +
        geom_col(width = 0.65) +
        scale_fill_manual(values = brand_pal, guide = "none") +
        labs(x = NULL, y = "Transactions") +
        theme_dash(cl) +
        theme(axis.text.x = element_text(angle = 30, hjust = 1))
    } else {
      # Full month sequence for the selected period (months with no sales show as 0)
      first_m <- as.Date(format(min(period_df()$purchase_date), "%Y-%m-01"))
      last_m  <- as.Date(format(max(period_df()$purchase_date), "%Y-%m-01"))
      
      counts <- t1_df() %>%
        mutate(month = as.Date(format(purchase_date, "%Y-%m-01"))) %>%
        count(month, name = "transactions")
      
      plot_data <- data.frame(month = seq(first_m, last_m, by = "month")) %>%
        left_join(counts, by = "month") %>%
        mutate(transactions = ifelse(is.na(transactions), 0L, transactions),
               tip = paste0(format(month, "%b %Y"), ": ", transactions, " transactions"))
      
      p <- ggplot(plot_data, aes(x = month, y = transactions, text = tip)) +
        geom_col(fill = brand_pal[[input$t1_brand]], width = 22) +
        scale_x_date(date_breaks = "1 month", date_labels = "%b %y") +
        labs(x = NULL, y = "Transactions") +
        theme_dash(cl) +
        theme(axis.text.x = element_text(angle = 45, hjust = 1))
    }
    
    as_plotly(p, cl, tooltip = "text")
  })
  
  # --- Line chart: cumulative sales (all brands combined, or the selected brand) ---
  output$plot_cum_sales <- renderPlotly({
    cl <- cols()
    line_col <- if (brand_selected()) brand_pal[[input$t1_brand]] else TEAL
    
    daily <- t1_df() %>%
      group_by(purchase_date) %>%
      summarise(daily_rev = sum(current_price, na.rm = TRUE), .groups = "drop") %>%
      arrange(purchase_date) %>%
      mutate(cumulative_sales = cumsum(daily_rev),
             tip = paste0(format(purchase_date, "%d %b %Y"), ": ",
                          format(round(cumulative_sales, 0), big.mark = ",")))
    
    p <- ggplot(daily, aes(x = purchase_date, y = cumulative_sales, group = 1, text = tip)) +
      geom_line(color = line_col, linewidth = 1) +
      labs(x = NULL, y = "Cumulative Sales Value") +
      theme_dash(cl)
    
    as_plotly(p, cl, tooltip = "text")
  })
  
  # --- Third graph: only shown when a particular brand is selected ---
  output$mix_ui <- renderUI({
    if (!brand_selected()) return(NULL)
    layout_columns(
      col_widths = c(-3, 6, -3),
      card(card_header(paste0("Sales Mix by Product Type: ", input$t1_brand)),
           plotlyOutput("plot_mix", height = H))
    )
  })
  
  # Sales value of the selected brand split by product type
  output$plot_mix <- renderPlotly({
    req(brand_selected())
    cl <- cols()
    
    d <- t1_df() %>%
      group_by(category) %>%
      summarise(v = round(sum(current_price, na.rm = TRUE), 0), .groups = "drop") %>%
      mutate(share = round(100 * v / sum(v), 1),
             category = factor(category, levels = cats),
             tip = paste0(category, ": ", format(v, big.mark = ","), " (", share, "% of brand sales)"))
    
    p <- ggplot(d, aes(x = category, y = v, fill = category, text = tip)) +
      geom_col(width = 0.65) +
      scale_fill_manual(values = cat_pal, guide = "none") +
      labs(x = NULL, y = "Sales Value") +
      theme_dash(cl) +
      theme(axis.text.x = element_text(angle = 30, hjust = 1))
    
    as_plotly(p, cl, tooltip = "text")
  })
  
  # ------------------------------------------------
  # TAB 2: Pricing & Markdowns (brand + product type filters)
  # ------------------------------------------------
  t2_brand_on <- reactive(!is.null(input$t2_brand) && input$t2_brand != ALL_BRANDS)
  t2_cat_on   <- reactive(!is.null(input$t2_cat) && input$t2_cat != ALL_PRODUCTS)
  
  t2_df <- reactive({
    d <- df
    if (t2_brand_on()) d <- d %>% filter(brand == input$t2_brand)
    if (t2_cat_on())   d <- d %>% filter(category == input$t2_cat)
    d
  })
  
  # What the boxplot and discounting charts compare (the dimension not fixed by the filters).
  # With no brand selected this is "Brand"; the titles update if the filters change it.
  box_var <- reactive({
    if (t2_brand_on() && t2_cat_on()) "season"
    else if (t2_brand_on()) "category"
    else "brand"
  })
  
  output$t2_box_title  <- renderText(paste0("Current Price by ", var_label[[box_var()]]))
  output$t2_disc_title <- renderText(paste0("Discounting by ", var_label[[box_var()]]))
  
  output$plot_price_dist <- renderPlotly({
    cl <- cols()
    d <- t2_df()
    n_bins <- if (nrow(d) >= 300) 30 else 15
    
    p <- ggplot(d, aes(x = current_price)) +
      geom_histogram(aes(y = after_stat(density)), bins = n_bins, fill = SKY, alpha = 0.75, color = cl$card) +
      geom_density(color = GOLD, linewidth = 1) +
      labs(x = "Current Price", y = "Density") +
      theme_dash(cl)
    
    as_plotly(p, cl)
  })
  
  output$plot_price_boxplot <- renderPlotly({
    cl <- cols()
    gv <- box_var()
    d <- t2_df()
    d$grp <- factor(d[[gv]], levels = lv(gv))
    
    p <- ggplot(d, aes(x = grp, y = current_price, fill = grp, color = grp)) +
      geom_boxplot(width = 0.5, alpha = 0.35) +
      scale_fill_manual(values = pal_for(gv), guide = "none") +
      scale_color_manual(values = pal_for(gv), guide = "none") +
      labs(x = NULL, y = "Current Price") +
      theme_dash(cl) +
      theme(axis.text.x = element_text(angle = 30, hjust = 1))
    
    as_plotly(p, cl)
  })
  
  # Scatter: original price vs current price, coloured by markdown level
  output$plot_price_scatter <- renderPlotly({
    cl <- cols()
    band_levels <- c("No markdown", "Up to 15%", "15-30%", "Over 30%")
    d <- t2_df() %>%
      mutate(band = cut(markdown_percentage, breaks = c(-Inf, 0, 15, 30, Inf),
                        labels = band_levels),
             tip = paste0(brand, " | ", category,
                          "<br>Original: ", original_price,
                          "<br>Current: ", current_price,
                          "<br>Markdown: ", markdown_percentage, "%"))
    
    rng <- range(c(d$original_price, d$current_price), na.rm = TRUE)
    
    p <- ggplot(d, aes(x = original_price, y = current_price, color = band, text = tip)) +
      geom_line(data = data.frame(x = rng, y = rng), aes(x = x, y = y),
                inherit.aes = FALSE, linetype = "dashed", color = cl$dim) +
      geom_point(alpha = 0.6, size = 1.6) +
      scale_color_manual(values = c("No markdown" = cl$none, "Up to 15%" = GOLD,
                                    "15-30%" = CORAL, "Over 30%" = "#A47783"),
                         name = "Markdown", drop = FALSE) +
      labs(x = "Original Price", y = "Current Price") +
      theme_dash(cl)
    
    as_plotly(p, cl, tooltip = "text")
  })
  
  # Discounting: share of items marked down + average depth (marked-down items only)
  output$plot_discount <- renderPlotly({
    cl <- cols()
    gv <- box_var()
    d <- t2_df()
    d$grp <- factor(d[[gv]], levels = lv(gv))
    
    summ <- d %>%
      group_by(grp) %>%
      summarise(
        share = mean(markdown_percentage > 0, na.rm = TRUE) * 100,
        depth = ifelse(any(markdown_percentage > 0, na.rm = TRUE),
                       mean(markdown_percentage[markdown_percentage > 0], na.rm = TRUE),
                       NA_real_),
        .groups = "drop"
      )
    
    long <- bind_rows(
      data.frame(grp = summ$grp, metric = "% of items marked down", value = summ$share),
      data.frame(grp = summ$grp, metric = "Avg discount depth (%)", value = summ$depth)
    ) %>%
      mutate(value = round(value, 1),
             tip = paste0(grp, ": ", value, "%"))
    
    p <- ggplot(long, aes(x = grp, y = value, fill = grp, text = tip)) +
      geom_col(width = 0.65) +
      facet_wrap(~ metric, scales = "free_y") +
      scale_fill_manual(values = pal_for(gv), guide = "none") +
      labs(x = NULL, y = NULL) +
      theme_dash(cl) +
      theme(axis.text.x = element_text(angle = 30, hjust = 1))
    
    as_plotly(p, cl, tooltip = "text")
  })
  
  # ------------------------------------------------
  # TAB 3: Ratings & Returns
  # ------------------------------------------------
  output$plot_return_rate <- renderPlotly({
    cl <- cols()
    sel <- input$rr_brands
    overall <- mean(df$is_returned, na.rm = TRUE) * 100
    
    ret_data <- df %>%
      group_by(brand) %>%
      summarise(return_rate = mean(is_returned, na.rm = TRUE) * 100, .groups = "drop") %>%
      mutate(highlight = if (length(sel) == 0) "yes" else ifelse(brand %in% sel, "yes", "no"),
             tip = paste0(brand, ": ", round(return_rate, 1), "%"))
    
    p <- ggplot(ret_data, aes(x = reorder(brand, -return_rate), y = return_rate,
                              fill = highlight, text = tip)) +
      geom_col(width = 0.6) +
      geom_hline(yintercept = overall, linetype = "dashed", color = cl$dim) +
      scale_fill_manual(values = c(yes = CORAL, no = cl$hl_off), guide = "none") +
      labs(x = NULL, y = "Return Rate (%)") +
      theme_dash(cl) +
      theme(axis.text.x = element_text(angle = 30, hjust = 1))
    
    as_plotly(p, cl, tooltip = "text")
  })
  
  # Bubble scatter: one bubble per brand
  output$plot_brand_bubble <- renderPlotly({
    cl <- cols()
    sel <- input$rr_brands
    
    b <- df %>%
      group_by(brand) %>%
      summarise(rating = mean(customer_rating, na.rm = TRUE),
                ret = mean(is_returned, na.rm = TRUE) * 100,
                n = n(), .groups = "drop") %>%
      mutate(hl = if (length(sel) == 0) "yes" else ifelse(brand %in% sel, "yes", "no"),
             tip = paste0(brand, "<br>Avg rating: ", round(rating, 2),
                          "<br>Return rate: ", round(ret, 1), "%",
                          "<br>Transactions: ", n))
    
    p <- ggplot(b, aes(x = rating, y = ret)) +
      geom_point(aes(size = n, color = brand, alpha = hl, text = tip)) +
      geom_text(aes(label = brand), color = cl$txt, size = 3, vjust = -1.6) +
      scale_color_manual(values = brand_pal, guide = "none") +
      scale_alpha_manual(values = c(yes = 0.9, no = 0.3), guide = "none") +
      scale_size(range = c(4, 12), guide = "none") +
      scale_y_continuous(expand = expansion(mult = 0.15)) +
      scale_x_continuous(expand = expansion(mult = 0.1)) +
      labs(x = "Average Rating", y = "Return Rate (%)") +
      theme_dash(cl)
    
    as_plotly(p, cl, tooltip = "text")
  })
  
  # Reasons: no brand = overall bar chart, 1 brand = that brand, 2 brands = side-by-side bars
  output$plot_return_reasons <- renderPlotly({
    cl <- cols()
    sel <- input$rr_brands
    
    d <- df %>% filter(is_returned == TRUE, !is.na(return_reason), return_reason != "")
    if (length(sel) > 0) d <- d %>% filter(brand %in% sel)
    validate(need(nrow(d) > 0, "No returned items for this selection."))
    
    reason_order <- d %>% count(return_reason, name = "total") %>% arrange(total)
    d <- d %>% mutate(return_reason = factor(return_reason, levels = reason_order$return_reason))
    
    plot_data <- if (length(sel) >= 2) {
      d %>% count(brand, return_reason, name = "count")
    } else {
      d %>% count(return_reason, name = "count")
    }
    
    p <- ggplot(plot_data, aes(x = return_reason, y = count)) +
      geom_col(fill = TEAL, width = 0.6) +
      coord_flip() +
      labs(x = NULL, y = "Returns") +
      theme_dash(cl)
    
    if (length(sel) >= 2) p <- p + facet_wrap(~ brand)
    
    as_plotly(p, cl)
  })
  
  # Ratings: no brand = boxplot by brand, 1 brand = histogram, 2 brands = side-by-side histograms
  output$plot_ratings <- renderPlotly({
    cl <- cols()
    sel <- input$rr_brands
    
    d <- df %>% filter(!is.na(customer_rating))
    if (length(sel) > 0) d <- d %>% filter(brand %in% sel)
    validate(need(nrow(d) > 0, "No rated items for this selection."))
    
    if (length(sel) == 0) {
      p <- ggplot(d, aes(x = brand, y = customer_rating, fill = brand, color = brand)) +
        geom_boxplot(width = 0.5, alpha = 0.35) +
        scale_fill_manual(values = brand_pal, guide = "none") +
        scale_color_manual(values = brand_pal, guide = "none") +
        labs(x = NULL, y = "Customer Rating") +
        theme_dash(cl) +
        theme(axis.text.x = element_text(angle = 30, hjust = 1))
    } else {
      p <- ggplot(d, aes(x = customer_rating)) +
        geom_histogram(breaks = seq(1, 5, by = 0.5), fill = GOLD, alpha = 0.85, color = cl$card) +
        scale_x_continuous(breaks = 1:5) +
        labs(x = "Customer Rating", y = "Transactions") +
        theme_dash(cl)
      
      if (length(sel) >= 2) p <- p + facet_wrap(~ brand)
    }
    
    as_plotly(p, cl)
  })
  
  # ------------------------------------------------
  # TAB 4: Data & Notes
  # ------------------------------------------------
  output$tbl_vars <- renderTable(var_tbl, striped = TRUE, spacing = "s", width = "100%")
  
  output$dl_proposal <- downloadHandler(
    filename = function() "Component1_Project_Proposal.pdf",
    content = function(file) {
      req(proposal_path)
      file.copy(proposal_path, file, overwrite = TRUE)
    }
  )
  
  output$dl_data <- downloadHandler(
    filename = function() "fashion_boutique_cleaned.csv",
    content = function(file) {
      write.csv(df[, orig_cols], file, row.names = FALSE, na = "")
    }
  )
}

# ==========================================
# 5. RUN APPLICATION
# ==========================================
shinyApp(ui = ui, server = server)