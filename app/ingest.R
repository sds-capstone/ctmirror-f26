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
  mutate(#priority  = priority %in% "yes",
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