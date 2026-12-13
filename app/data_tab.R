# Module - Data tab

clean_table <- function(d) {
  d <- d |>
    select(-any_of(c("value", "tooltip", "count_moe", "denom_moe", "pct_moe", "moe"))) |>
    rename(any_of(c(Year = "year", Town = "town", Estimate = "count", `Upper MOE`= "upper", 
                    `Lower MOE` = "lower", Percent = "pct", `Out of` = "denom"))) |>
    drop_na()
  if (all(d$Percent == 100)) d <- select(d, -Percent, -`Out of`)
  if ("Percent" %in% names(d)) d <- d |> mutate(`Lower MOE` = round(`Lower MOE`,2), `Upper MOE` = round(`Upper MOE`, 2))
  d
}

render_num_dt <- function(df) {
  num_cols   <- which(names(df) %in% c("Estimate", "Percent", "Out of", "Upper MOE", "Lower MOE")) - 1
  text_cols  <- setdiff(seq_along(df) - 1, num_cols)
  comma_cols <- intersect(c("Estimate", "Out of"), names(df))
  moe_cols   <- intersect(c("Upper MOE", "Lower MOE"), names(df))
  dt <- DT::datatable(
    df, rownames = FALSE,
    selection = "none",
    filter = "top",
    options = list(dom = "t", paging = FALSE, ordering = TRUE,
                   columnDefs = list(
                     list(className = "dt-right", targets = num_cols),
                     list(className = "dt-left",  targets = text_cols)))
  )
  if (length(comma_cols)) {
    dt <- DT::formatCurrency(dt, comma_cols, currency = "", interval = 3,
                             mark = ",", digits = 0)
  }
  if (length(moe_cols)) {
    dt <- DT::formatCurrency(dt, moe_cols, currency = "", interval = 3, mark = ",",
    digits = if ("Percent" %in% names(df)) 2 else 0)
  }
  if ("Percent" %in% names(df)) dt <- DT::formatRound(dt, "Percent", digits = 2)
  dt
}

data_UI <- function(id) {
  ns <- NS(id)
  tagList(
    card(card_header("Town Data for Maps"), p("Each row represents one Connecticut town from the most recent ACS 5-year estimates. Estimate is the number of people or households (or the median, for medians); Percent is Estimate as a share of Out of."), DT::DTOutput(outputId = NS(id, "town_table"))),
    downloadButton(outputId = NS(id, "download_map_data"), label = "Download Data"),
    card(card_header("Statewide Data for Time Series"),
         p("Each row represents a year for all of Connecticut from the ACS 1-year estimates. There is no 2020 release."), DT::DTOutput(outputId = NS(id, "time_series"))),
    downloadButton(outputId = NS(id, "download_time_series"), label = "Download Data"),
    card(card_header("Town/State/Country Data for Compare Towns"), 
      p("Each row represents a 5-year estimate for a selected location."), DT::DTOutput(outputId = NS(id, "multi_ts"))),
    downloadButton(outputId = NS(id, "download_multi_ts"), label = "Download Data"),
  )
}

data_Server <- function(id, ct, time_series_data, multi_ts, var_label) {
  moduleServer(id, function(input, output, session) {
    
    town_data <- reactive(ct() |> sf::st_drop_geometry() |> clean_table())
    state_data <- reactive(time_series_data() |> clean_table())
    multi_data <- reactive(multi_ts() |> clean_table() |>
      rename(Location = geo_name)) 
    
    output$town_table <- DT::renderDT(render_num_dt(town_data()))
    
    output$download_map_data <- downloadHandler(
      filename = function() {paste0(gsub(" ", "_", var_label()), ".csv")},
       content = function(file) {
         write.csv(town_data(), file, row.names = FALSE)}
     ) 

    output$time_series <- DT::renderDT(render_num_dt(state_data()))

    yr_range <- reactive({
      min <- time_series_data() |> pull(year) |> min()
      max <- time_series_data() |> pull(year) |> max()
      list(min = min, max = max)
    })

    output$download_time_series <- downloadHandler(
      filename = function() {paste0(gsub(" ", "_", var_label()), "_Statewide_", yr_range()$min, "-", yr_range()$max, ".csv")},
       content = function(file) {
         write.csv(state_data(), file, row.names = FALSE)}
     ) 


    output$multi_ts <- DT::renderDT(render_num_dt(multi_data()))
    output$download_multi_ts <- downloadHandler(
      filename = function() {paste0(gsub(" ", "_", var_label()), "_Compare_Towns_", yr_range()$min, "-", yr_range()$max, ".csv")},
       content = function(file) {
         write.csv(multi_data(), file, row.names = FALSE)}
     ) 
    
  })
}
