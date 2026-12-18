# Module - Find variables tab

find_variables_ui <- function(id) {
  ns <- NS(id)
  tagList(
    card(
      dataTableOutput(outputId = NS(id, "table")),
      card_footer(
        actionButton(ns("call_api"), "Please select a row first", class = "btn-primary")
      )
    ),
  )
}

find_variables_server <- function(id, glossary, vars, census_key) {
  moduleServer(id, function(input, output, session) {

    # Dictionary to join raw data output from API calls. Identical to workflow in get_data
    dict <- vars |>
      rename(variable = "name") |>
      select(variable, table, label)

    # get_acs() with the table's _001 line as the denominator (summary_est). Some tables,
    # e.g. the B98 data-quality tables, publish no margins of error, and get_acs() errors
    # when summary_var has no MOE column. Then fetch without summary_var and take
    # summary_est from the _001 line ourselves.
    fetch_acs <- function(tbl, ...) {
      tryCatch(
        get_acs(table = tbl, summary_var = paste0(tbl, "_001"), ...),
        error = function(e) {
          get_acs(table = tbl, ...) |>
            group_by(GEOID) |>
            mutate(summary_est = estimate[variable == paste0(tbl, "_001")][1],
                   summary_moe = NA_real_) |>
            ungroup()
        }
      )
    }

    # Error text without the console color codes ("[31m✖ [39m")
    clean_msg <- function(e) cli::ansi_strip(conditionMessage(e))

    # Glossary of beat-encoded variables from the xlsx file in the directory
    # Some column names are changed for easiest user readability
    glossary <- glossary |>
      rename(code = "name", variable = "concept") |>
      select(-label) |>
      mutate(
        beat = as.character(beat),
        `high priority` = factor(`high priority`)
      ) 
    
    display_names <- set_names(c("Census Code", "Variable", "Table", "Beat", "Already Loaded"))

    # Every table stays listed, but these can't be fetched (they're also left out of vars
    # in ingest.R): Puerto Rico tables (code ends in PR) have no Connecticut data, and
    # tables tagged only "meta" are data-quality measures we don't use
    not_fetchable <- str_detect(glossary$table, "PR$") |
      str_detect(coalesce(glossary$beat, ""), "^\\s*meta\\s*$")

    # Producing the filterable table using the glossary data frame
    output$table <- renderDT({
      datatable(glossary, filter = "top", selection = "single",
        colnames = str_to_title(names(display_names)))
    })

    # Fetch the corresponding table of the row the user clicked on
    selected_table <- reactive({
      index <- input$table_rows_selected # DT automatically detects row index
      if (length(index) != 1) return(NULL)
      as.character(glossary[["table"]][index])
    })

    # TRUE when the selected row is one that can't be fetched
    selected_blocked <- reactive({
      index <- input$table_rows_selected
      length(index) == 1 && not_fetchable[index]
    })

    # Keep button label in sync with table row selection
    # Runs once at the start and every time a selection changes
    observe({
      i <- selected_table()
      if (is.null(i)) {
        updateActionButton(session, "call_api", label = "Download New Data: Select a Row")
        shinyjs::disable("call_api") # makes button unclickable if nothing is selected
      } else if (selected_blocked()) {
        why <- ifelse(str_detect(i, "PR$"), " is a Puerto Rico table with no Connecticut data",
                      " is a data-quality (meta) table and can't be fetched here")
        updateActionButton(session, "call_api", label = paste0(i, why))
        shinyjs::disable("call_api")
      } else {
        updateActionButton(session, "call_api", label = paste0("Click to Get Data For: ", i))
        shinyjs::enable("call_api")
      }
    })

    # Define empty list for non-priority selections and reactive for storing 
    empty_result <- list(table = NULL, row_acs5 = NULL, row_acs1 = NULL)
    acs_new <- reactiveVal(empty_result)

    # Clear stored results when row selection changes
    observeEvent(input$table_rows_selected, {
      acs_new(empty_result)
    }, ignoreNULL = FALSE)

    # Call API when user clicks button
    observeEvent(input$call_api, {
      i <- selected_table()
      
      # Exit if no row or a non-fetchable row is selected (the button is disabled then, but just in case)
      if (is.null(i) || selected_blocked()) {
        acs_new(empty_result)
        return()
      }

      # API calls wrapped in progress bar! For user comfort! 
      withProgress(message = paste("Fetching", i), value = 0, {

        # ACS 5-year call
        incProgress(0.1, detail = "5-year ACS, town-level") # incrementing progress bar by 10%
        result1 <- tryCatch(
          fetch_acs(
            i,
            geography = "county subdivision",
            state = "CT",
            year = 2024,
            output = "tidy",
            geometry = FALSE,
            survey = "acs5",
            key = census_key
          ),
          error = function(e) {
            message("Skipping ", i, ": ", clean_msg(e))
            showNotification(paste0("Couldn't get ", i, ": ", clean_msg(e)),
                             type = "error")
            NULL
          }
        )

        # Cleaning steps for 5year, same as in get_data file
        if (!is.null(result1)) {
          ct_geo <- tigris::county_subdivisions(state = "CT", year = 2024, cb = TRUE) |>
            dplyr::select(GEOID, NAME, geometry)
          result1 <- result1 |>
            select(-NAME) |>
            left_join(dict, by = "variable") |>
            mutate(pct = (estimate / summary_est) * 100) |>
            left_join(ct_geo, by = "GEOID") |>
            mutate(town = sub(" town.*", "", NAME)) |>
            select(-NAME) |>
            sf::st_as_sf()
        }

        # ACS 1-year call
        years <- setdiff(2005:format(Sys.time(), "%Y"), 2020) # dynamic end year based on system time, skipping 2020
        step <- 0.85 / length(years) # step length for progress bar incrementation!

        result2 <- lapply(years, function(x) {
          incProgress(step, detail = paste("1-year ACS, ", x)) # incrementing progress bar every year in the loop

          df <- tryCatch(
            fetch_acs(
              i,
              geography = "state",
              state = "CT",
              survey = "acs1",
              geometry = FALSE,
              year = x,
              key = census_key
            ),
            error = function(e) {
              message("Skipping ", x, ": ", clean_msg(e))
              NULL
            }
          )
          if (is.null(df)) return(NULL)
          mutate(df, year = x)
        }) |>
          bind_rows()     

        # Potential error handling(not quite sure we need this) and cleaning (same as in get_data)
        if (nrow(result2) == 0) {
          result2 <- NULL
          showNotification(paste0("No 1-year data found for ", i), type = "warning")
        } else {
          result2 <- result2 |>
            select(-NAME) |>
            left_join(dict, by = "variable") |>
            mutate(pct = (estimate / summary_est) * 100)
        }
      })

      # Updating reactive object with a list of the ad hoc objects
      acs_new(list(table = i, row_acs5 = result1, row_acs1 = result2))
    })

    # Return reactive list
    acs_new
  })
}
