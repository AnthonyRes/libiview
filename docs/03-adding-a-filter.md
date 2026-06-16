# Guide 3 — Adding a global filter

The filter bar at the top applies across every tab. It lives entirely in
**`R/mod_filter.R`** and adding a dimension is two coordinated edits: a control
in the UI, and a `filter()` line in the server. Existing filters (age, sex,
completer) are good templates.

Filters operate only on `survey`; `scored` and `cnb` are automatically narrowed
to the surviving `subject_id`s, so every tab respects your new filter for free.

## Step 1 — Add the control (`mod_filter_ui`)

Append to the `items` list, guarded by `has_col()` so the control only appears
when the column is present (this keeps the bar working on minimal datasets):

```r
if (has_col(survey, "dem_race")) {
  items <- c(items, list(div(
    class = "filter-item",
    tags$span("Race", class = "filter-label"),
    checkboxGroupInput(
      ns("race"), label = NULL,
      choices  = sort(unique(stats::na.omit(survey$dem_race))),
      selected = sort(unique(stats::na.omit(survey$dem_race))),
      inline   = TRUE
    )
  )))
}
```

(For a numeric variable use `sliderInput()` and set its bounds from the data,
the way the age control is initialised in `mod_filter_server`.)

## Step 2 — Apply it (`mod_filter_server`, inside the `filtered` reactive)

```r
if (has_col(survey, "dem_race") && length(input$race) > 0) {
  survey_f <- survey_f |> filter(dem_race %in% input$race)
}
```

Add it alongside the existing age/sex/completer filter lines, all of which
narrow `survey_f` before `scored`/`cnb` are derived.

## Step 3 (optional) — Wire up Reset

So the Reset button restores your control, add a line to the
`observeEvent(input$reset, { ... })` block:

```r
if (has_col(survey, "dem_race")) {
  updateCheckboxGroupInput(session, "race",
    selected = sort(unique(stats::na.omit(survey$dem_race))))
}
```

## Notes

- Derive choices from the data (`unique(...)`) rather than hardcoding them, so
  the filter adapts to whatever dataset is loaded — that's how the Sex filter
  works.
- If a filter should keep `NA` rows (as Sex does), use
  `filter(is.na(var) | var %in% input$...)`.
- The "N of N participants" badge updates automatically; no change needed.
