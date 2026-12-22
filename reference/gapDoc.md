# Helper for consistent documentation of `gap`.

Helper for consistent documentation of `gap`.

## Arguments

- gap:

  Number of days between two subsequent cohort entries to be merged in a
  single cohort record. Must be a single non-negative integerish numeric
  value (defaults to `0`). In `collapseCohorts` and `unionCohorts`,
  `Inf` merges all entries within the same observation period.
