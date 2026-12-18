# Module - Tutorial
# Tour steps are in www/tour.js

tour_ui <- function() {
  tagList(
    tags$head(
      tags$link(rel = "stylesheet", href = "driver/driver.css"),
      tags$link(rel = "stylesheet", href = "tour.css"),
      tags$script(src = "driver/driver.js.iife.js"),
      tags$script(src = "tour.js")
    ),

    # Welcome popup, only shown on first visit
    tags$div(
      class = "modal fade", id = "tour-welcome", tabindex = "-1",
      `aria-labelledby` = "tour-welcome-title", `aria-hidden` = "true",
      tags$div(
        class = "modal-dialog modal-dialog-centered",
        tags$div(
          class = "modal-content",
          tags$div(
            class = "modal-header",
            tags$h4(class = "modal-title", id = "tour-welcome-title", "Welcome to the CT Mirror Data Dashboard"),
            tags$button(type = "button", class = "btn-close", `data-bs-dismiss` = "modal", `aria-label` = "Close")
          ),
          tags$div(
            class = "modal-body",
            p("Explore U.S. Census data for every town in Connecticut: maps, trends over time, and downloadable tables."),
            p("New here? Take a quick tour of the main features. It takes about a minute."),
            p(class = "text-muted small mb-0", "You can start the tour anytime from the About tab.")
          ),
          tags$div(
            class = "modal-footer",
            tags$button(type = "button", class = "btn btn-outline-secondary", `data-bs-dismiss` = "modal", "Skip"),
            tags$button(type = "button", class = "btn btn-primary", id = "tour-welcome-start", "Take the tour")
          )
        )
      )
    )
  )
}
