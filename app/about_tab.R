# Module - About tab (tour, ACS background, how to use each tab, FAQ)

about_ui <- function(id) {
  ns <- NS(id)
  tagList(
    p(class = "mt-3", "New here? Take a quick tour of the main features. ",
      tags$button(type = "button", class = "btn btn-primary btn-sm ms-1", `data-tour-start` = NA, "Take the tour")),
    card(h5("What is the American Community Survey?"), 
    p("The U.S. Census Bureau authors the American Community Survey (ACS), a publicly available data set started in 2005 to collect information about demographics, education, economics, 
        housing, and more. About 3.5 million residential addresses are sampled yearly across the country. Read more on the ", tags$a(href = "https://www.census.gov/programs-surveys/acs.html", "Census Bureau"), "website."),
    h5("Central ACS Data Products"), 
    p("There are different types of ACS releases, including 1-Year Estimates, which contains 12-month data for areas with 
        populations of 65,000+ individuals, and 5-Year Estimates, which merges 60-month data for areas of all population sizes."),
    h5("Our Data Products"), 
    p("The following data products are available for download on the Data tab:"), 
    tags$ul(
      tags$li(strong("Town Data for Maps")," (corresponding to the map on the Home tab). These data come from the most recent ACS 5-year estimates."),
      tags$li(strong("Statewide Data for Time Series"), " (corresponding to the time series on the Home tab). These data come from the span of ACS 1-year estimates starting in 2005 up until the most recent release."),
      tags$li(strong("Town/State/Country Data for Compare Towns"), " (corresponding to the Compare Towns tab). These data are a compilation of town, statewide, and country 5-year estimates over time.")
    )
    ),

    card(
      card_header("How to Use This Dashboard"),
      p("Everything starts in the ", strong("sidebar"), " on the left. Pick a ", strong("Beat"),
        " (a topic like Housing or Education), then a ", strong("Variable"),
        " within it. Depending on the variable, extra dropdowns appear so you can narrow it down ",
        "(for example, by sex or age group). Your picks stay the same when you switch tabs."),
      accordion(
        id = ns("how_to"),
        open = FALSE,
        accordion_panel(
          "Home",
          tags$ul(
            tags$li(strong("Map:"), " each Connecticut town is shaded by its value. Hover over a town to see its number. ",
                    "Click the expand icon in the corner of the map to view it full screen."),
            tags$li(strong("Summary panel:"), " the 3 highest and 3 lowest towns, plus the Connecticut and U.S. values for comparison."),
            tags$li(strong("See Full Dataset:"), " takes you to the Data tab with the full table behind the map."),
            tags$li(strong("Time series:"), " how the statewide value has changed over the years. Hover over a point to see its value.")
          )
        ),
        accordion_panel(
          "Compare Towns",
          p("Shows the variable chosen in the sidebar over time for any towns you pick, alongside Connecticut and the U.S. ",
            "Type in the ", strong("Select towns"), " box to add a town, and click the × next to a name to remove it. ",
            "Click a name in the chart's legend to hide or show that line.")
        ),
        accordion_panel(
          "Find Variables",
          p("The dashboard comes with a set of variables already loaded. This tab lists every variable in the American Community Survey, ",
            "so you can add ones that aren't loaded yet."),
          tags$ol(
            tags$li("Use the search boxes above each column to find a variable (for example, type a keyword in the Variable column)."),
            tags$li("Click a row to select it. The ", strong("Already Loaded"), " column tells you if it's already in the sidebar."),
            tags$li("Click the button at the bottom of the table to download the data. This can take a minute."),
            tags$li("When it's done, the new variable is added to the sidebar dropdowns and selected for you.")
          )
        ),
        accordion_panel(
          "Data",
          p("Shows the tables behind each chart, filtered by your sidebar picks:"),
          tags$ul(
            tags$li(strong("Town Data for Map:"), " one row per town (Home tab map)."),
            tags$li(strong("Statewide Data for Time Series:"), " one row per year for Connecticut (Home tab time series)."),
            tags$li(strong("Town/State/Country Data for Compare Towns:"), " one row per place and year (Compare Towns tab).")
          ),
          p("Use the boxes above each column to filter, click a column name to sort, and click ",
            strong("Download Data"), " under a table to save it as a CSV file.")
        )
      )
    ),

    card(
      card_header("Frequently Asked Questions"),
      accordion(
        id = ns("faq"),
        open = FALSE,
        accordion_panel(
          "Why are some towns grey on the map?",
          p("A town is grey when there's no data for it, or when the estimate is too uncertain to show. ",
            "Every number from the survey comes with a margin of error. If the margin of error is larger than the estimate itself, ",
            "we leave the town grey instead of showing a number that could be misleading. Hovering over the town tells you which case it is.")
        ),
        accordion_panel(
          "Why don't the numbers on the map match the time series?",
          p("They come from two different Census products. The map uses ", strong("5-year estimates"),
            ", which pool five years of responses so there's enough data for every town, even small ones. ",
            "The statewide time series uses ", strong("1-year estimates"),
            ", which are more current but only published for places with 65,000+ residents. ",
            "Because they cover different time periods, the two can differ.")
        ),
        accordion_panel(
          "Why is 2020 missing from the time series?",
          p("The Census Bureau didn't publish its standard 1-year estimates for 2020, because the COVID-19 pandemic disrupted data collection that year.")
        ),
        accordion_panel(
          "What does \"Percent of\" do?",
          p("When you've picked from two or more filters, \"Percent of\" chooses what the percent is out of. ",
            "For example, with ", em("Male"), " and ", em("Under 5 years"), " picked:"),
          tags$ul(
            tags$li(strong("Everyone:"), " the percent of all people who are males under 5."),
            tags$li(strong("Male:"), " the percent of males who are under 5."),
            tags$li(strong("Under 5 years:"), " the percent of children under 5 who are male.")
          )
        ),
        accordion_panel(
          "Why can I pick several options for some variables but only one for others?",
          p("Counts of people or households can be added together, so you can pick several groups and see their total. ",
            "Medians, averages and rates can't be added up (two median incomes don't add up to a meaningful number), ",
            "so for those variables you see one group at a time.")
        ),
        accordion_panel(
          "It says \"The Census doesn't publish that combination.\" What does that mean?",
          p("The Census Bureau doesn't release a number for every possible mix of groups. Try setting one of the filters back to \"All\".")
        ),
        accordion_panel(
          "I added a variable on Find Variables, but it's not in the sidebar. Why?",
          p("The sidebar only lists variables that have data for Connecticut towns, because they need to go on the map. ",
            "Some variables are only published for larger areas. When that happens, you'll see a message saying the variable has no town-level data.")
        ),
        accordion_panel(
          "Why can't I download some rows on Find Variables?",
          p("Two kinds of tables can't be added: Puerto Rico tables (codes ending in \"PR\"), which have no Connecticut data, ",
            "and data-quality tables (beat \"meta\"), which describe the survey itself, not people. The button tells you when a row can't be downloaded.")
        ),
        accordion_panel(
          "What is a margin of error, and what's the shaded band on the charts?",
          p("The American Community Survey asks a sample of households, not everyone, so every number is an estimate. ",
            "The margin of error shows how far off the estimate could be. The shaded band around each line, ",
            "and the Lower MOE and Upper MOE columns on the Data tab, show the range the true value most likely falls in. ",
            "A wide band means the estimate is less certain.")
        ),
        accordion_panel(
          "Can I use this data in a story?",
          p("Yes. The data is public, from the U.S. Census Bureau's American Community Survey. Download it from the Data tab. ",
            "Mention whether you're using 1-year or 5-year estimates, and be careful comparing towns whose margins of error overlap.")
        )
      )
    )
  )
}
