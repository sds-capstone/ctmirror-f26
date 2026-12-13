about_ui <- function(id) {
  ns <- NS(id)
  tagList(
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
  ))
}