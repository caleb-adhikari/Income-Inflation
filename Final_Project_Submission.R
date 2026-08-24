# Final_Project_Submission.R

# ── 1. Setup & Data Loading ───────────────────────────────────────────────────
library(tidyverse)
library(scales)
library(plotly)
library(waffle)
library(treemapify)
library(shiny)

# Execute the prep script to load all data, themes, and palettes into the environment
source("data_prep.R")

# ── Visualization 1: Income & Inflation ───────────────────────────────────────
master_v1 <- master |>
  transmute(
    year,
    income_idx = nominal_median_income / nominal_median_income[year == 1984] * 100,
    cpi_idx    = cpi_all / cpi_all[year == 1984] * 100
  )

plot_ly(master_v1, x = ~year) |>
  add_trace(y = ~cpi_idx, name = "CPI", type = "scatter", mode = "lines",
            line = list(color = "#e74c3c", dash = "dash", width = 2),
            hovertemplate = "Year: %{x}<br>Index: %{y:.1f}<extra></extra>") |>
  add_trace(y = ~income_idx, name = "Income", type = "scatter", mode = "lines",
            line = list(color = "#2471a3", width = 3),
            hovertemplate = "Year: %{x}<br>Index: %{y:.1f}<extra></extra>") |>
  add_trace(y = ~cpi_idx, fill = "tonexty", fillcolor = "rgba(36,113,163,0.1)",
            type = "scatter", mode = "none", showlegend = FALSE, hoverinfo = "skip") |>
  layout(
    title = list(text = "<b>Income & Inflation</b>", font = list(size = 18, family = "Georgia", color = "#222222")),
    xaxis = list(title = "", tickvals = seq(1984, 2024, by = 4), tickfont = list(family = "Georgia"), showgrid = FALSE),
    yaxis = list(title = "Index (1984 = 100)", range = c(80, 350), gridcolor = "#e5e5e5"),
    legend = list(orientation = "h", x = 0.25, y = -0.25),
    paper_bgcolor = "#ffffff", plot_bgcolor = "#ffffff", hovermode = "x unified",
    margin = list(b = 80, t = 60, l = 60, r = 40),
    annotations = list(list(
      x = 0, y = -0.22, xref = "paper", yref = "paper", align = "left", showarrow = FALSE,
      text = "<i>Income = Nominal Median Household Income. CPI = Consumer Price Index.<br>Sources: U.S. Census Bureau via FRED; BLS via FRED.</i>",
      font = list(size = 9, color = "#999999", family = "Georgia")
    ))
  )

# ── Visualization 2: Wages vs. Productivity Gap ───────────────────────────────
prod_wide_84 <- prod_long_84 |> pivot_wider(names_from = series, values_from = index_1984_100)
vals_2024    <- prod_wide_84 |> filter(year == 2024) |> as.list()
gap_2024     <- round(vals_2024$Productivity - vals_2024$`Compensation (Pay)`, 1)

ggplot(prod_long_84, aes(x = year, y = index_1984_100, color = series)) +
  geom_ribbon(data = prod_wide_84, aes(x = year, ymin = `Compensation (Pay)`, ymax = Productivity),
              inherit.aes = FALSE, fill = pal$benchmark, alpha = 0.08) +
  geom_line(linewidth = 1.4) +
  annotate("segment", x = 2024, xend = 2024, y = vals_2024$`Compensation (Pay)`, yend = vals_2024$Productivity,
           color = pal$benchmark, linewidth = 0.8, arrow = arrow(ends = "both", length = unit(0.15, "cm"))) +
  annotate("text", x = 2021, y = (vals_2024$Productivity + vals_2024$`Compensation (Pay)`) / 2,
           label = paste0(gap_2024, " %"), color = pal$benchmark, size = 3.5, fontface = "italic", family = "Georgia") +
  scale_color_manual(values = c("Productivity" = pal$benchmark, "Compensation (Pay)" = pal$income)) +
  scale_x_continuous(breaks = seq(1984, 2024, by = 4)) +
  scale_y_continuous(breaks = seq(80, 220, by = 20)) +
  labs(
    title = "Workers Produce More — But Take Home Less",
    subtitle = "Net productivity and worker compensation indexed to 1984 = 100",
    x = NULL, y = "Index (1984 = 100)", caption = "Source: EPI State of Working America Data Library."
  ) + theme_squeeze() + theme(legend.position = "top")

# ── Visualization 3: Wage Percentiles Animated Bar Chart (Plotly) ─────────────
wage_filtered <- wage_long |>
  filter(percentile %in% c("10th", "50th", "90th"), year >= 1984) |>
  mutate(percentile = factor(percentile, levels = c("10th", "50th", "90th")),
         label = paste0("$", round(real_hourly_wage, 2), "/hr"))

plot_ly(wage_filtered, x = ~percentile, y = ~real_hourly_wage, color = ~percentile,
        frame = ~year, text = ~label, textposition = "outside", type = "bar",
        colors = c("10th" = "#1565C0", "50th" = "#558B2F", "90th" = "#B71C1C"),
        hovertemplate = "%{x} percentile: %{text}<extra></extra>") |>
  layout(
    title = list(text = "<b>The Top Has Pulled Away From Everyone Else</b>", font = list(size = 18, family = "Georgia")),
    xaxis = list(title = "", showgrid = FALSE), yaxis = list(title = "Real Hourly Wage (2024 $)", range = c(0, 85)),
    showlegend = FALSE, margin = list(b = 80, t = 80, l = 60, r = 40),
    annotations = list(list(
      x = 0, y = 1.08, xref = "paper", yref = "paper", align = "left", showarrow = FALSE,
      text = "<i>Real hourly wages in 2024 dollars at the 10th, 50th, and 90th percentile. Source: EPI Data Library.</i>",
      font = list(size = 9, color = "#999999", family = "Georgia")
    ))
  ) |>
  animation_opts(frame = 200, transition = 150, easing = "linear") |>
  animation_slider(currentvalue = list(prefix = "Year: "))

# ── Visualization 4: CPI Components Lollipop Chart ────────────────────────────
master_v5 <- master |>
  filter(year == 2024) |>
  transmute(
    `Overall CPI`         = (cpi_all / master$cpi_all[master$year == 1984] - 1) * 100,
    `Medical Care`        = (cpi_medical / master$cpi_medical[master$year == 1984] - 1) * 100,
    Rent                  = (cpi_rent / master$cpi_rent[master$year == 1984] - 1) * 100,
    `Tuition & Childcare` = (cpi_tuition / master$cpi_tuition[master$year == 1984] - 1) * 100,
    Food                  = (cpi_food / master$cpi_food[master$year == 1984] - 1) * 100
  ) |>
  pivot_longer(everything(), names_to = "category", values_to = "growth") |>
  mutate(category = fct_reorder(category, growth))

ggplot(master_v5, aes(x = growth, y = category)) +
  geom_segment(aes(x = 0, xend = growth, y = category, yend = category), color = pal$neutral, linewidth = 0.8) +
  geom_point(aes(color = growth), size = 5) +
  geom_vline(xintercept = 0, color = pal$neutral, linewidth = 0.4) +
  geom_text(aes(label = paste0("+", round(growth, 0), "%")), hjust = -0.3, size = 3.5, family = "Georgia", color = "gray30") +
  scale_color_gradient(low = pal$income, high = pal$benchmark) +
  scale_x_continuous(labels = function(x) paste0("+", x, "%"), limits = c(0, 900), breaks = seq(0, 800, by = 100)) +
  labs(
    title = "Individual Cost Category Breakdown Since 1984",
    subtitle = "Cumulative % price growth per category, 1984–2024",
    x = "% Growth Since 1984", y = NULL, caption = "Source: BLS via FRED. All categories indexed to 1984 = 100."
  ) + theme_squeeze() + theme(legend.position = "none", panel.grid.major.y = element_blank())

# ── Visualization 5: Home Price vs CPI vs Income Indexed ──────────────────────
master_v4 <- master |>
  transmute(
    year,
    `Median Home Price`       = median_home_price / median_home_price[year == 1984] * 100,
    `Overall CPI`             = cpi_all / cpi_all[year == 1984] * 100,
    `Median Household Income` = nominal_median_income / nominal_median_income[year == 1984] * 100
  ) |>
  pivot_longer(-year, names_to = "series", values_to = "index") |>
  mutate(series = factor(series, levels = c("Median Home Price", "Overall CPI", "Median Household Income")))

ggplot(master_v4, aes(x = year, y = index, color = series)) +
  geom_line(linewidth = 1.4) +
  geom_hline(yintercept = 100, linetype = "dashed", color = pal$neutral, linewidth = 0.5) +
  scale_color_manual(values = c("Median Home Price" = pal$benchmark, "Overall CPI" = "#e67e22", "Median Household Income" = pal$income)) +
  scale_x_continuous(breaks = seq(1984, 2024, by = 8)) +
  scale_y_continuous(breaks = seq(100, 600, by = 100)) +
  labs(
    title = "Housing Costs Have Left Incomes Far Behind",
    subtitle = "Median home price, overall CPI, and household income indexed to 1984 = 100",
    x = NULL, y = "Index (1984 = 100)", color = NULL, caption = "Sources: U.S. Census Bureau & HUD via FRED."
  ) + theme_squeeze()

# ── Visualization 6: Rent vs Income Overlapping Cumulative Growth ─────────────
overlapping_bar_data <- raw_ipums |>
  filter(HHINCOME < 9999999, RENTGRS > 0) |>
  mutate(decade = case_when(YEAR == 1980 ~ "1980s", YEAR == 1990 ~ "1990s", YEAR == 2000 ~ "2000s", YEAR == 2010 ~ "2010s", TRUE ~ "2020s")) |>
  group_by(decade) |>
  summarise(median_income = median(HHINCOME, na.rm = TRUE), median_rent = median(RENTGRS * 12, na.rm = TRUE)) |>
  mutate(Rent = (median_rent - median_rent[1]) / median_rent[1] * 100, Income = (median_income - median_income[1]) / median_income[1] * 100) |>
  filter(decade != "1980s")

ggplot(overlapping_bar_data) +
  geom_col(aes(x = decade, y = Income, fill = "Income"), width = 0.5, alpha = 0.4) +
  geom_col(aes(x = decade, y = Rent, fill = "Rent"), width = 0.25, alpha = 0.9) +
  geom_text(aes(x = decade, y = Income, label = paste0("+", round(Income, 0), "%")), vjust = 1.5, color = "#2c3e50", fontface = "bold", family = "Georgia", size = 3.5) +
  geom_text(aes(x = decade, y = Rent, label = paste0("+", round(Rent, 0), "%")), vjust = -0.5, color = pal$benchmark, fontface = "bold", family = "Georgia", size = 3.5) +
  scale_fill_manual(values = c("Rent" = pal$benchmark, "Income" = pal$income)) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, max(overlapping_bar_data$Rent) + 40)) +
  labs(
    title = "Rent Literally Outgrowing Household Earnings",
    subtitle = "Cumulative growth comparison (Thin bar = Rent growth | Wide background bar = Income growth)",
    x = NULL, y = "Cumulative Growth Since 1980s", fill = NULL, caption = "Source: IPUMS USA, University of Minnesota."
  ) + theme_squeeze() + theme(legend.position = "none")

# ── Shiny App 1: CPI Treemap Explorer ─────────────────────────────────────────
shinyApp(
  ui = fluidPage(
    theme = bslib::bs_theme(bootswatch = "flatly"),
    titlePanel("CPI Category Growth Explorer"),
    sidebarLayout(
      sidebarPanel(
        sliderInput("year_range", "Select year range:", min = 1984, max = 2024, value = c(1984, 2024), sep = ""),
        hr(),
        checkboxGroupInput("categories", "Select categories to show:", choices = sort(unique(cpi_subcategories$category)), selected = sort(unique(cpi_subcategories$category))),
        hr(),
        actionButton("submit", "Update Chart", style = "background-color: #1a6ebd; color: white; width: 100%;")
      ),
      mainPanel(plotOutput("treemap", height = "550px"), br(), p("Box size = relative growth rate. Darker blue = faster growth.", style = "color: #999999; font-size: 12px;"))
    )
  ),
  server = function(input, output) {
    data <- eventReactive(input$submit, {
      base <- cpi_subcategories |> filter(year == input$year_range[1], category %in% input$categories) |> select(series_id, base_value = value)
      end  <- cpi_subcategories |> filter(year == input$year_range[2], category %in% input$categories) |> select(series_id, end_value = value)
      
      cpi_subcategories |>
        filter(category %in% input$categories, !str_detect(subcategory, "Overall")) |>
        distinct(series_id, category, subcategory) |>
        left_join(base, by = "series_id") |> left_join(end, by = "series_id") |>
        filter(!is.na(base_value), !is.na(end_value), base_value > 0) |>
        mutate(
          category = if_else(category == "Transportation", "Transport", if_else(category == "Apparel", " ", category)),
          subcategory = if_else(category == " ", "Apparel", subcategory),
          growth = (end_value / base_value - 1) * 100,
          label = paste0(subcategory, "\n+", round(growth, 1), "%")
        ) |> filter(growth > 0) |> distinct(category, subcategory, .keep_all = TRUE)
    }, ignoreNULL = FALSE)
    
    output$treemap <- renderPlot({
      req(data())
      ggplot(data(), aes(area = growth, fill = growth, label = label, subgroup = category)) +
        geom_treemap() + geom_treemap_subgroup_border(color = "white", size = 3) +
        geom_treemap_subgroup_text(place = "topleft", color = "white", fontface = "bold", size = 18, family = "Georgia", alpha = 1) +
        geom_treemap_text(color = "white", size = 13, fontface = "bold", family = "Georgia", place = "centre", reflow = TRUE) +
        scale_fill_gradient(low = "#aed6f1", high = "#1a3a6b", name = "% Growth") +
        labs(title = paste0("CPI Category Growth: ", input$year_range[1], " to ", input$year_range[2])) +
        theme_squeeze() + theme(legend.position = "right")
    })
  }
)

# ── Shiny App 2: Purchasing Power Calculator ──────────────────────────────────
shinyApp(
  ui = fluidPage(
    theme = bslib::bs_theme(bootswatch = "flatly"),
    titlePanel("Purchasing Power Calculator"),
    sidebarLayout(
      sidebarPanel(
        numericInput("income", "Enter a household income ($):", value = 50000, min = 1000, step = 1000),
        sliderInput("base_year", "Select the starting year:", min = 1984, max = 2023, value = 1984, sep = ""),
        hr(),
        actionButton("calculate", "Calculate", style = "background-color: #1a6ebd; color: white; width: 100%;")
      ),
      mainPanel(uiOutput("summary_cards"), br(), plotOutput("purchasing_plot", height = "400px"))
    )
  ),
  server = function(input, output) {
    result <- eventReactive(input$calculate, {
      base_cpi    <- master$cpi_all[master$year == input$base_year]
      current_cpi <- master$cpi_all[master$year == 2024]
      
      list(
        needed_today = input$income * (current_cpi / base_cpi),
        income = input$income, base_year = input$base_year,
        timeline = master |> mutate(equiv_income = input$income * (cpi_all / base_cpi))
      )
    }, ignoreNULL = FALSE)
    
    output$summary_cards <- renderUI({
      req(result()); r <- result()
      fluidRow(
        column(4, div(style = "background: #f8f9fa; padding: 20px; border-radius: 8px; text-align: center;", h4("Income Entered", style = "color: #999999; font-size: 13px;"), h2(paste0("$", comma(r$income)), style = paste0("color: ", pal$income, ";")))),
        column(4, div(style = "background: #f8f9fa; padding: 20px; border-radius: 8px; text-align: center;", h4(paste0("Needed Today (", r$base_year, " Power)"), style = "color: #999999; font-size: 13px;"), h2(paste0("$", comma(r$needed_today)), style = paste0("color: ", pal$benchmark, ";")))),
        column(4, div(style = "background: #f8f9fa; padding: 20px; border-radius: 8px; text-align: center;", h4(paste0("Power Lost Since ", r$base_year), style = "color: #999999; font-size: 13px;"), h2(paste0("-$", comma(r$needed_today - r$income)), style = "color: #c0392b;")))
      )
    })
    
    output$purchasing_plot <- renderPlot({
      req(result()); r <- result()
      ggplot(r$timeline, aes(x = year)) +
        geom_line(aes(y = equiv_income), color = pal$benchmark, linewidth = 1.4) +
        geom_hline(yintercept = r$income, linetype = "dashed", color = pal$income, linewidth = 0.8) +
        annotate("text", x = 1987, y = r$income * 1.03, label = paste0("$", comma(r$income), " in ", r$base_year), color = pal$income, size = 3.5, family = "Georgia", fontface = "italic") +
        scale_x_continuous(breaks = seq(1984, 2024, by = 4)) +
        scale_y_continuous(labels = label_dollar()) +
        labs(title = paste0("What Would $", comma(r$income), " from ", r$base_year, " Be Worth Today?"), x = NULL, y = "Equivalent Income (Nominal $)") +
        theme_squeeze()
    })
  }
)

