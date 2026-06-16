# Guide 2 — Adding variables (view, stratify, or both)

A variable can play up to three roles. Where you register it depends on what you
want to do with it. All registration happens in **`R/config.R`**.

> **Prerequisite for every case:** the column must actually exist in `survey`.
> `build_ui_config()` (in `R/data_load.R`) intersects the lists below with the
> columns present in the data and silently drops anything missing. For real data
> that means it's in your survey export; for the **demo**, add it to
> `data-raw/generate_synthetic.R` and re-run that script.

## Case A — View it (chart + frequency table on the Demographics tab)

Add it to `DEMO_FIELDS` and give it a label in `FIELD_LABELS`:

```r
DEMO_FIELDS <- c(
  "sex", "completer", "dem_race",
  ...,
  "my_new_var"            # ← add
)

FIELD_LABELS <- c(
  sex = "Sex", completer = "Survey Completer", dem_race = "Race",
  ...,
  my_new_var = "My New Variable"   # ← add
)
```

The Demographics tab's variable picker is built directly from `DEMO_FIELDS`, so
it now shows up there.

## Case B — Stratify by it (the "Stratify by" dropdown on every tab)

`STRAT_CHOICES` is built *from* `DEMO_FIELDS`:

```r
STRAT_CHOICES <- c(
  "None" = "None", "Sex" = "sex", "Age Group" = "age_years",
  setNames(DEMO_FIELDS, FIELD_LABELS[DEMO_FIELDS])
)
```

So **anything you add in Case A is automatically available to stratify by** — no
extra step.

If you want a variable that's stratify-only (usable to split charts but *not*
listed as a demographic to chart), add it directly to `STRAT_CHOICES` instead of
`DEMO_FIELDS`:

```r
STRAT_CHOICES <- c(
  "None" = "None", "Sex" = "sex", "Age Group" = "age_years",
  setNames(DEMO_FIELDS, FIELD_LABELS[DEMO_FIELDS]),
  "Site" = "site"        # ← stratify-only
)
```

## Case C — Both

Do Case A. That covers viewing *and* stratifying, since `STRAT_CHOICES` derives
from `DEMO_FIELDS`.

## Special cases

- **Coded REDCap values** (numbers that should display as labels): add the
  column to `REDCAP_RECODE_FIELDS` and make sure `survey_dict` is set in your
  config profile. The `pfnc` loader will convert codes → factor labels.
- **A continuous variable you want binned for stratification** (the way
  `age_years` becomes "Age Group"): extend `resolve_strat()` in
  `R/utils_data.R` with a branch that bins your variable, mirroring the
  `age_years` case. Categorical variables need no such logic.

## Quick reference

| Goal | Edit | Auto-effect |
|------|------|-------------|
| Chart/table it | `DEMO_FIELDS` + `FIELD_LABELS` | also becomes a strat option |
| Stratify only | `STRAT_CHOICES` | — |
| Both | `DEMO_FIELDS` + `FIELD_LABELS` | — |
| Coded → labels | `REDCAP_RECODE_FIELDS` (+ `survey_dict`) | — |
| Binned continuous strat | `resolve_strat()` in `utils_data.R` | — |
