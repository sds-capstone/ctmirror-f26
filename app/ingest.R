library(tidyverse)
library(readxl)

file <- "acs5_2024_variables.xlsx"
vars <- read_excel(file, sheet = "All Variables") |>
  select(name, label, table) |>
  inner_join(read_excel(file, sheet = "Variable Coding") |>
               select(table, concept, beats = beat, priority = `high priority`),
              by = "table") |>
  # Drop tables tagged only "meta" (data quality). Meta tables that also have another beat
  # stay and are listed under those beats; "meta" itself is never shown as a beat.
  # Puerto Rico tables (code ends in PR) have no Connecticut data
  filter(!str_detect(table, "PR$"),
         !str_detect(coalesce(beats, ""), "^\\s*meta\\s*$")) |>
  mutate(
census_concept = concept,   # Census wording, kept for the filter names
         concept = concept |>        # the name shown in the app
           str_replace("^Sex by Age$", "Sex") |> # B01001 becomes "Sex"
           str_remove(" by Sex by Age") |>  # "X by Sex by Age" becomes "X"
           str_remove("^Sex by Age by ") |> # "Sex by Age by X" becomes "X"
           str_replace("^Median Value", "Median Home Value"),      
    var_label = paste0(concept, ": ",
                            label |>
                              str_remove("^Estimate!!") |>
                              str_remove_all(":| ?--") |>
                              str_replace_all("!!", " > ")))

table_beats <- vars |>
  distinct(table, beat = beats) |>
  separate_longer_delim(beat, delim = ",") |>
  mutate(beat = str_to_lower(str_trim(beat))) |>
  filter(beat != "meta")

# NEW (codes over time): the Census sometimes reuses a code for a different line
# (B05005_002 = "Entered 2000 or later" until 2011, "Entered 2010 or later" after).
# match_codes() looks up what each code meant IN THAT YEAR and moves the row to the
# code with the same wording in the xlsx. Rows whose wording no longer exists are dropped...

# Pure renames (same meaning, new words). Add a line when you find another one.
# Left side: old wording, lowercase (a regex, so escape brackets with \\). Right side: today's wording.
renamed <- c(
  "\\(in \\d{4} inflation-adjusted dollars\\)" = "(inflation-adjusted dollars)",  # each year is in its own year's dollars (B19013, B19301, B25122, ...)
  "public transportation \\(excluding taxicab\\)" = "public transportation",         # B08301
  "worked at home" = "worked from home",                                               # B08301
  "high school graduate, ged, or alternative" = "high school graduate (includes equivalency)",  # B15002
  "bottled, tank, or lp gas" = "bottled or tank gas (propane, butane, etc.)",          # B25040
  "2\\.0\\s+and over" = "2.00 and over",                                               # B05010 ratio to poverty
  "(population of one race!![^!]*?) alone$" = "\\1"                                   # C02003: "White" = "White alone"
)

# Spelling rules that never change meaning:
#   capitals, colons, spaces, hyphens, periods, commas, brackets, $ and accents are ignored
#   ("Foreign-born" = "foreign born", "U.S." = "US", "Total:" = "Total")
#   "&" = "and", "%" = "percent"
same_label <- function(x) {
  x |>
    str_to_lower() |>
    str_remove_all(":") |>
    str_replace_all(renamed) |>
    str_remove("^estimate!!") |>
    str_replace_all("&", " and ") |>
    str_replace_all("%", " percent") |>
    str_remove_all("[^a-z0-9!]")
}

match_codes <- function(data, survey) {
  then <- map(unique(data$year), \(y) tryCatch(
    load_variables(y, survey, cache = TRUE) |>
      transmute(variable = str_remove(name, "E$"), year = y, wording = same_label(label)),
    error = function(e) { message("No variable list for ", survey, " ", y, ", dropping that year"); NULL })) |>
    list_rbind()

  now <- vars |>
    transmute(new_variable = name, table, label, wording = same_label(label))

  data |>
    select(-any_of(c("table", "label"))) |>
    inner_join(then, by = c("variable", "year")) |>
    mutate(table = str_remove(variable, "_\\d+$")) |>
    inner_join(now, by = c("table", "wording")) |>
    mutate(variable = new_variable) |>
    select(-wording, -new_variable)
}