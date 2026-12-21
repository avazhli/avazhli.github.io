# Interactive Shiny App for weekly U.S. gasoline and diesel prices.
# Data: U.S. Energy Information Administration (EIA), via TidyTuesday (2025-07-01)

library(shiny)
library(bslib)
library(tidyverse)
thematic::thematic_shiny(font = "auto")

# ---- Data ----------------------------------------------------------
gas <- read_csv("gas_prices.csv", show_col_types = FALSE) |>
  filter(formulation == "all" | is.na(formulation)) |>
  mutate(fuel  = str_to_title(fuel),      #"gasoline" -> "Gasoline"
        grade = str_to_title(str_replace_all(grade, "_", " "))   # "ultra_low_sulfur" -> "Ultra Low Sulfur"
  )

# ---- Colors/Theme---- ----------------------------------------------
japandi_theme <- bs_theme(
  bg = "#F2EFE9", fg = "#3A3A3A",               # background, font
  primary = "#734E30",   # primary button colors, secondary
  base_font    = font_google("Lato"), 
  heading_font = font_google("Cormorant Garamond")
)

grade_colors <- c("#734E30", "#8F9E8B", "#C28E7A", "#464831")

color_box <- value_box_theme(bg = "#a7b0a4", fg = "#3A3A3A")

# ---- User interface -------------------------------------------------
ui <- page_sidebar(
  title = "U.S. Weekly Fuel Prices Explorer",
  theme = japandi_theme,
  tags$style(".bslib-value-box .value-box-value { font-family: 'Lato', sans-serif !important; font-weight: 700; }"),

  sidebar = sidebar(
    radioButtons("fuel", "Fuel", choices = c("Gasoline", "Diesel")),
    checkboxGroupInput("grades", "Grades", choices = NULL),   # filled in by the server
    sliderInput("years", "Years",
                min = year(min(gas$date)), max = year(max(gas$date)),
                value = c(2000, year(max(gas$date))), sep = ""),
    helpText("Average U.S. retail price per gallon, including taxes,",
             "published weekly by the EIA. Not adjusted for inflation.")
  ),

  # Headline numbers for input
  layout_columns(
    value_box(title = "Highest weekly price", value = textOutput("max_price"),
              p(textOutput("max_date")), theme = color_box),
    value_box(title = "Lowest weekly price", value = textOutput("min_price"),
              p(textOutput("min_date")), theme = color_box),
    value_box(title = "Change over the period", value = textOutput("change"), 
              theme = color_box)
  ),

  card(
    card_header("Price per gallon over time"),
    plotOutput("price_plot", height = "400px")
  )
)

# ---- Server ---------------------------------------------------------
server <- function(input, output, session) {

  # When the fuel changes, show only that fuel's grades
  observeEvent(input$fuel, {
    grades <- gas |> filter(fuel == input$fuel) |> distinct(grade) |> pull(grade)
    grades <- c("All", setdiff(grades, "All"))
    updateCheckboxGroupInput(session, "grades", choices = grades, selected = "All")
  })

  # Data for the selected fuel, grades and years
  selected <- reactive({
    req(input$grades)
    gas |>
      filter(fuel == input$fuel,
             grade %in% input$grades,
             year(date) >= input$years[1],
             year(date) <= input$years[2])
  })

  # The "All" grade series is used for the headline numbers
  overall <- reactive({
    d <- gas |>
      filter(fuel == input$fuel, grade == "All",
             year(date) >= input$years[1], year(date) <= input$years[2])
    validate(need(nrow(d) > 0, "No data for these years."))
    d
  })

  # ---- Headline numbers ----
  output$max_price <- renderText(scales::dollar(max(overall()$price)))
  output$max_date  <- renderText({
    d <- slice_max(overall(), price, n = 1, with_ties = FALSE)
    paste("Week of", format(d$date, "%b %d, %Y"))
  })
  output$min_price <- renderText(scales::dollar(min(overall()$price)))
  output$min_date  <- renderText({
    d <- slice_min(overall(), price, n = 1, with_ties = FALSE)
    paste("Week of", format(d$date, "%b %d, %Y"))
  })
  output$change <- renderText({
    d <- arrange(overall(), date)
    pct <- (last(d$price) - first(d$price)) / first(d$price)
    paste0(if (pct >= 0) "+" else "", scales::percent(pct, accuracy = 1))
  })

  # ---- Plot ----
  output$price_plot <- renderPlot({
    d <- selected()
    validate(need(nrow(d) > 0, "This grade has no data in the selected years."))
    ggplot(d, aes(x = date, y = price, color = grade)) +
      geom_line(linewidth = 0.7) +
      scale_color_manual(values = grade_colors) +
      scale_y_continuous(labels = scales::dollar) +
      labs(x = "Year", y = "Average retail price (dollars per gallon)", color = "Grade") +
      theme_minimal(base_size = 14) +
      theme(plot.background  = element_rect(fill = "#F2EFE9", color = NA),
            panel.grid.minor = element_blank(),
            legend.position  = "bottom")
  })
}

shinyApp(ui, server)
