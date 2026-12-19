# Module - Home tab (map and statewide trend)
# The controls live in the app-wide sidebar (sidebar.R); this module only reads its selection.

# acs5_end_year is computed inside home_server() from the data (see below) so captions update automatically when the data is refreshed.

# Map and time series (go in the tab body)

home_ui <- function(id) {
  ns <- NS(id)
  tagList(
    # Summary-panel styles: keep the tables inside the card instead of forcing a sideways scrollbar
    tags$style(HTML("
      .summary-card h3 { font-size: 1.2rem; line-height: 1.3; overflow-wrap: anywhere; }
      .summary-card h4 { font-size: 1rem; margin-top: .5rem; }
      .summary-card table { width: 100%; font-size: .85rem; margin-bottom: .5rem; }
      .summary-card td, .summary-card th { white-space: normal; overflow-wrap: anywhere; }
      .summary-card .card-body { overflow-x: hidden; overflow-y: auto; }

      /* Scroll shadows: a soft shadow appears at the top/bottom edge of the summary
         whenever there is more content to scroll to, and disappears at the ends */
      .summary-card .card-body {
        background:
          linear-gradient(#fff 30%, rgba(255,255,255,0)) center top / 100% 40px no-repeat local,
          linear-gradient(rgba(255,255,255,0), #fff 70%) center bottom / 100% 40px no-repeat local,
          radial-gradient(farthest-side at 50% 0, rgba(0,0,0,.18), rgba(0,0,0,0)) center top / 100% 14px no-repeat scroll,
          radial-gradient(farthest-side at 50% 100%, rgba(0,0,0,.18), rgba(0,0,0,0)) center bottom / 100% 14px no-repeat scroll;
      }

      /* Always-visible scrollbar (macOS hides scrollbars until you scroll) */
      .summary-card .card-body::-webkit-scrollbar { width: 8px; }
      .summary-card .card-body::-webkit-scrollbar-track { background: transparent; }
      .summary-card .card-body::-webkit-scrollbar-thumb { background: #c9c9c9; border-radius: 4px; }
      .summary-card .card-body::-webkit-scrollbar-thumb:hover { background: #a0a0a0; }
      @supports not selector(::-webkit-scrollbar) {
        .summary-card .card-body { scrollbar-width: thin; scrollbar-color: #c9c9c9 transparent; }
      }
    ")),
    layout_columns(
      # The map fills its card, so the
      # height goes on the card, not on leafletOutput. fill = FALSE stops layout_columns
      # from stretching either card to the row height.
      card(leafletOutput(ns("map")), height = 500, fill = FALSE, full_screen = TRUE),
            card(class = "summary-card", height = 500, fill = FALSE,
              h3(textOutput(ns("card_header"))),
              h4("Top 3 Towns"),
              tableOutput(ns("top_3_towns")),
              h4("Bottom 3 Towns"),
              tableOutput(ns("bottom_3_towns")),
              h4(textOutput(ns("ct_sum"))),
              h4(textOutput(ns("us_sum"))),
              actionButton(inputId = ns("view_data"), label = "See Full Dataset", class = "btn-primary")
            ),
      # Responsive split instead of a fixed 9/3: the summary gets more room on
      # laptop-width screens (100% zoom) and stacks under the map on small ones
      col_widths = breakpoints(sm = 12, lg = c(7, 5), xxl = c(8, 4))
          ),
    uiOutput(ns("map_caption")),
    plotlyOutput(ns("time_series")),
    uiOutput(ns("trend_caption")), 
  )
}

advanced_ui <- function(id, acs5_ts) {
  ns <- NS(id)
  tagList(
    tags$p(
      class = "lead",
      style = "font-size: 1rem; margin: 12px 0;",
      "Compare towns, Connecticut and the U.S. on one measure across years."
    ),
    selectizeInput(
      ns("geos"), "Select towns",
    choices  = unique(acs5_ts$geo_name),
    selected = c("United States ", "Connecticut ", "Hartford "),
    multiple = TRUE,
    width    = "100%",
    options  = list(plugins = list("remove_button"),
                    placeholder = "Type to search...")
    ),
    plotlyOutput(ns("multi")),
    uiOutput(ns("multi_caption"))
  )
}

# sel: the selection returned by sidebar_server() (tbl, picks, percent_of)
home_server <- function(id, acs5, acs1, acs5_ts, sel) {

  # Latest ACS 5-year window end year, read from the time-series data (has a `year` column) instead of hard-coded. Captions and summary filters read this!
  acs5_end_year <- max(acs5_ts$year, na.rm = TRUE)

  towns <- reactive({acs5() |>

    sf::st_drop_geometry() |>
    filter(!str_detect(town, "not defined"))})
  shapes <- reactive({acs5()[!duplicated(acs5()$GEOID) & !str_detect(acs5()$town, "not defined"), c("GEOID", "town")]})

  moduleServer(id, function(input, output, session) {

    # Codes that match the picks; skip = a dim to ignore (for the denominator).
    # If the Census publishes that exact group as its own line (e.g. "Male"), use it;
    # otherwise add up the matching leaves.
    matching_codes <- function(skip = NULL) {
      p <- compact(sel$picks()[setdiff(names(sel$picks()), skip)])
      if (all(lengths(p) == 1)) {
        lines <- filter(vars, table == sel$tbl()$id)
        exact <- lines$name[label_path(lines$label) == paste(unlist(p), collapse = "!!")]
        if (length(exact) == 1) return(exact)
      }
      leaves <- sel$tbl()$leaves
      keep <- rep(TRUE, nrow(leaves))
      for (d in setdiff(names(sel$picks()), skip)) {
        chosen <- sel$picks()[[d]]
        if (length(chosen) > 0) keep <- keep & leaves[[d]] %in% chosen
      }
      leaves$code[keep]
    }

    # Not additive: the one line whose label is exactly the picks, e.g. "Female!!Bachelor's degree"
    single_code <- reactive({
      t <- sel$tbl()
      if (nrow(t$leaves) <= 1) return(c(t$leaves$code, paste0(t$id, "_001"))[1])
      chosen <- unlist(sel$picks())
      chosen <- chosen[chosen != "All"]
      rows <- filter(vars, table == t$id)
      code <- rows$name[label_path(rows$label) == paste(chosen, collapse = "!!")]
      validate(need(length(code) == 1, "The Census doesn't publish that combination. Try \"All\" for one of the filters."))
      code
    })

    # The line one level up from the picked line ("Rented > Over 30 Percent" -> "Rented")
    parent_code <- reactive({
      rows <- filter(vars, table == sel$tbl()$id)
      path <- label_path(rows$label[rows$name == single_code()])
      rows$name[label_path(rows$label) == str_remove(path, "(^|!!)[^!]*$")]
    })

    codes <- reactive({
      if (!sel$tbl()$additive) return(single_code())
      codes <- matching_codes()
      validate(need(length(codes) > 0, "No lines match these picks. Try clearing a filter."))
      codes
    })


    shows_percent <- reactive(sel$tbl()$additive || sel$tbl()$of_parent)

    format_value <- function(x) {
      if (shows_percent()) paste0(round(x, 1), "%")
      else if (sel$tbl()$dollars) dollar(x)
      else comma(x)
    }

    # Functions for getting sums and proportions of MOE - https://www.census.gov/content/dam/Census/library/publications/2018/acs/acs_general_handbook_2018_ch08.pdf
    moe_sum <- function(x) sqrt(sum(x^2))
    moe_prop <- function(num, den, moe_num, moe_den) {
      p <- num / den
      radicand <- moe_num^2 - p^2 * moe_den^2
      radicand <- ifelse(!is.na(radicand) & radicand < 0,
                        moe_num^2 + p^2 * moe_den^2, 
                        radicand)
      sqrt(radicand) / den * 100
    }
    
    # Adds up towns or acs1 by `group` ("GEOID" or "year"): count, pct and its denominator
    summarise_codes <- function(data, group) {
      codes <- codes()
      d <- data |>
        filter(variable %in% codes) |>
        group_by(across(all_of(group))) |>
        filter(all(codes %in% variable)) |>
        summarise(
          count = sum(estimate), 
          count_moe = moe_sum(moe),
          pct = sum(pct), 
          denom = if ("summary_est" %in% names(data)) first(summary_est) else count / pct * 100,
          denom_moe = if ("summary_moe" %in% names(data)) coalesce(first(summary_moe),0) else NA_real_, #changes NA-->0
          .groups = "drop")
      
      if (sel$percent_of() != "table") {
        denom_codes <- matching_codes(skip = sel$percent_of())
        denoms <- data |>
          filter(variable %in% denom_codes) |>
          group_by(across(all_of(group))) |>
          filter(all(denom_codes %in% variable)) |>
          summarise(denom = sum(estimate), denom_moe = moe_sum(moe), .groups = "drop")
        d <- d |>
          select(-denom, -denom_moe) |>
          left_join(denoms, by = group) |>
          mutate(pct = count / denom * 100)
      }

      if (sel$tbl()$of_parent) {
        parent_code <- parent_code()
        d <- data |>
          filter(variable == parent_code) |>
          group_by(across(all_of(group))) |>
          summarise(denom = sum(estimate), denom_moe = moe_sum(moe), .groups = "drop") |>
          right_join(select(d, -denom, -denom_moe), by = group) |>
          mutate(pct = count / denom * 100)
      }
      d |>
        mutate(
          pct_moe = moe_prop(count, denom, count_moe, denom_moe),
          value = if (shows_percent()) pct else count,
          moe = if (shows_percent()) pct_moe else count_moe,
          lower = pmax(value - moe, 0),
          upper = value + moe
        )
    }

    var_label <- reactive({
      chosen <- unlist(sel$picks())
      chosen <- chosen[chosen != "All"]
      if (length(chosen) == 0) sel$tbl()$concept else paste0(sel$tbl()$concept, ": ", paste(chosen, collapse = ", "))
    })

    # Every town stays on the map; towns with nobody in the table (0 of 0) are gray
    ct <- reactive({
      left_join(shapes(), summarise_codes(towns(), "GEOID"), by = "GEOID") |>
        mutate(value = if_else(is.finite(value), value, NA)) |>
        mutate(value = if_else(count >= moe, value, NA)) # If MOE is larger than the estimate, set to NA
    })

    # Reactive vars and outputs for summary panel on Home Tab 

    # title of summary panel 
    output$card_header <- renderText({
      var_label()
    })

    # creates the table of top 3 towns 
    top_3 <- reactive({
      ct() |>
      sf::st_drop_geometry() |>
      arrange(desc(if (shows_percent()) pct else count)) |>
      transmute(Town = town, Estimate = comma(count), Percent = pct) |>
      head(3)
    })

    # top 3 output
    output$top_3_towns <- renderTable({
      top_3()
    }, width = "100%", spacing = "xs")

    # creates the table of bottom 3 towns
    bottom_3 <- reactive({
      ct() |>
      sf::st_drop_geometry() |>
      arrange(if (shows_percent()) pct else count) |>
      transmute(Town = town, Estimate = comma(count), Percent = pct) |>
      head(3)
    })

    # bottom 3 output 
    output$bottom_3_towns <- renderTable({
      bottom_3()
    }, width = "100%", spacing = "xs")
    
    # finds row for the most recent acs5 year in connecticut 
    ct_summary <- reactive({
      summary_panel() |> 
      filter(geo_name == "Connecticut" & year == acs5_end_year)
    })

    # ct: either gives % or estimate depending on if its a proportion or a total/median 
    ct_value <- reactive({
      dataset <- ct_summary()
      value <- if (shows_percent()) dataset$pct else dataset$count
      format_value(value)
    })

    # ct: formats text output
    output$ct_sum <- renderText({
      output <- paste0("Connecticut (", acs5_end_year, "): ", ct_value())
      output
    })

    # finds row for the most recent acs5 year in the united states
    us_summary <- reactive({
      summary_panel() |> 
      filter(geo_name == "United States" & year == acs5_end_year)
    })
    
    # us: either gives % or estimate depending on if its a proportion or a total/median 
    us_value <- reactive({
      dataset <- us_summary()
      value <- if (shows_percent()) dataset$pct else dataset$count
      format_value(value)
    })

    # us: formats text output
    output$us_sum <- renderText({
      output <- paste0("United States (", acs5_end_year, "): ", us_value())
      output
    })

    # Shared plotly cleanup so titles, axis labels and legends aren't clipped:
    # automargin grows the margins to fit tick labels, and the top margin leaves room for a wrapped title
    tidy_plotly <- function(p) {
      p |>
        plotly::layout(
          margin = list(t = 80, r = 10, b = 10, l = 10),
          xaxis = list(automargin = TRUE),
          yaxis = list(automargin = TRUE)
        ) |>
        plotly::config(responsive = TRUE)
    }

    # Long variable names run off the plot; wrap them onto multiple lines
    wrap_title <- function(x, width = 70) str_wrap(x, width)

    time_series_data <- reactive({
      summarise_codes(acs1(), "year") |>
        filter(is.finite(value)) |>
        mutate(tooltip = paste0(year, ": ", format_value(value)))
    })

    default_geos <- c("United States", "Connecticut", "Hartford")
    observe({
      geos <- sort(unique(trimws(acs5_ts$geo_name)))
      updateSelectizeInput(session, "geos",
                           choices  = geos,
                           selected = intersect(default_geos, geos),
                           server   = TRUE)
    })

    multi_ts <- reactive({
      
      filtered <- acs5_ts |> 
        mutate(geo_name = trimws(geo_name))|>
        filter(geo_name %in% input$geos)
      
      summarise_codes(data = filtered, group = c("geo_name", "year")) |>
        filter(is.finite(value)) |>
        mutate(tooltip = paste0(year, ": ", format_value(value)))
    })

    # clone of multi_ts without filter for geos, used for ct & us summary panel stats
    summary_panel <- reactive({
      
      filtered <- acs5_ts |> 
        mutate(geo_name = trimws(geo_name))
      
      summarise_codes(data = filtered, group = c("geo_name", "year")) |>
        filter(is.finite(value)) |>
        mutate(tooltip = paste0(year, ": ", format_value(value)))
    })



    # Map (same as the main Home map; hover also shows the count for percents)
    output$map <- renderLeaflet({
      d <- ct()
      # A table with no town values (e.g. none published for CT) would crash colorNumeric()
      validate(need(any(is.finite(d$value)), "The Census publishes no Connecticut town data for this selection."))
      pal <- colorNumeric(palette = "magma", domain = d$value)
      pal_reverse <- colorNumeric(palette = "magma", domain = d$value, reverse = TRUE)
      labels <- case_when(
        (d$moe > d$count) ~ paste0(d$town, ": Error Exceeds Estimate"),
        is.na(d$value) ~ paste0(d$town, ": no data"),
        .default = paste0(d$town, ": ", format_value(d$value),
                       if (shows_percent()) if_else(is.finite(d$denom),
                                                    paste0(" (", comma(d$count), " of ", comma(d$denom), ")"), ""))
      )
      
      leaflet() |>
        addProviderTiles(providers$OpenStreetMap) |>
        addPolygons(data = d,
                    color = ~pal_reverse(value),
                    weight = 0.5,
                    smoothFactor = 0.2,
                    fillOpacity = 0.75,
                    label = labels,
                    highlightOptions = highlightOptions(
                      color = "red",
                      weight = 2,
                      bringToFront = TRUE)) |>
        addLegend(
          position = "bottomright",
          pal = pal,
          values = d$value,
          title = str_replace_all(str_wrap(var_label(), 30), "\n", "<br>"),
          labFormat = labelFormat(
            prefix = if (!sel$tbl()$additive && sel$tbl()$dollars) "$" else "",
            suffix = if (shows_percent()) "%" else "",
            big.mark = ",",
            transform = function(x) sort(x, decreasing = TRUE)))
    })

    # Time series (same as the main Home one)
    output$time_series <- renderPlotly({
      d <- time_series_data()
      validate(need(nrow(d) > 0, "No 1-year data for this selection."))
      g <- suppressWarnings(ggplot(d, aes(x = year, y = value)) +
        geom_line(linewidth = 0.8) +
        geom_ribbon(aes(ymin = lower, ymax = upper), fill = "grey", alpha = 0.2) +
        geom_point(aes(text = tooltip)) +
        theme_minimal() +
        labs(title = wrap_title(paste0("CT Over Time: ", var_label())), x = "Year", y = NULL) +
        scale_y_continuous(labels = \(x) format_value(x), limits = c(0, NA)))
      plotly::ggplotly(g, tooltip = "text") |> tidy_plotly()
    })

    # Captions: where the numbers come from (one under the map, one under the trend)
    output$map_caption <- renderUI({
      tags$p(
        class = "text-muted small mt-2",
        "Map: ", acs5_end_year - 4, "–", acs5_end_year, " American Community Survey (ACS) ",
        "5-year estimates. These estimates pool five years of survey responses, which makes them reliable ",
        "for every town in Connecticut. However, these estimates are less current than 1-year ACS data. Grey regions indicate either no data or a Margin of Error (MOE) that exceeds the estimated value.",
      
      )
    })

    # Output: comparative time series
    output$multi <- renderPlotly({
      validate(need(nrow(multi_ts()) > 0, "No 5-year data for this selection."))
      g <- suppressWarnings(ggplot(multi_ts(), aes(x = year, y = value)) +
        geom_ribbon(aes(ymin = lower, ymax = upper, group = geo_name, fill = geo_name), alpha = 0.2) +
        geom_line(aes(color = geo_name, group = geo_name), linewidth = 0.8) + 
        geom_point(aes(text = tooltip)) +
        guides(fill = "none") + # need for getting rid of legend bug
        theme_minimal() +
        labs(title = wrap_title(var_label()), x = "Year", y = NULL, color = "Location", fill = "Location") +
        scale_y_continuous(labels = \(x) format_value(x), limits = c(0, NA))
      )

      plotly::ggplotly(g, tooltip = "text") |> tidy_plotly()
    })

     # Caption for the compare towns tab 
    output$multi_caption <- renderUI({
      tags$p(
        class = "text-muted small mt-2",
        "Comparative Trend: ", min(multi_ts()$year, na.rm = TRUE), "–", acs5_end_year, " American Community Survey (ACS) ",
        "5-year estimates. These estimates pool five years of survey responses, which makes them reliable ",
        "to compare across towns, statewide, and nationally. However, these estimates are less current than 1-year ACS data."
      )
    })

    # Wording follows the selected variable (ad hoc variables may lack 1-year data)
    output$trend_caption <- renderUI({
      table_id <- sel$tbl()$id
      y1 <- sort(unique(as.numeric(acs1()$year[startsWith(acs1()$variable, paste0(table_id, "_"))])))
      y1 <- y1[is.finite(y1)]

      if (length(y1) == 0) {
        text <- "Trend: no ACS 1-year data is available for this variable, so there is no statewide time series."
      } else {
        gaps <- setdiff(seq(min(y1), max(y1)), y1)
        # Collapse runs of missing years: c(2006:2015, 2020) -> "2006–2015", "2020"
        as_ranges <- function(x) {
          runs <- split(x, cumsum(c(1, diff(x) != 1)))
          vapply(runs, \(r) if (length(r) == 1) as.character(r) else paste0(min(r), "–", max(r)), character(1))
        }
        text <- paste0(
          "Trend: statewide ACS 1-year estimates, ", min(y1),
          if (max(y1) > min(y1)) paste0("–", max(y1)),
          if (length(gaps) > 0) paste0(" (no data for ", paste(as_ranges(gaps), collapse = ", "),
                                       if (2020 %in% gaps) "; the Census Bureau did not publish standard 1-year estimates for 2020", ")"),
          ". 1-year estimates are the most current, but they come from a smaller sample and are only ",
          "published for areas with 65,000+ residents, so they are not available for most towns. ",
          "They can differ from the 5-year estimates on the map, so compare the two with care."
        )
      }
      tags$p(class = "text-muted small mt-2", text)
    })

    list(ct = ct, time_series_data = time_series_data, multi_ts = multi_ts, var_label = var_label, view_data = reactive(input$view_data))
  })
}
