# Helper for consistent documentation of `dateColumns` and `returnReason`.

Helper for consistent documentation of `dateColumns` and `returnReason`.

## Arguments

- dateColumns:

  Character vector indicating date columns in the cohort table to
  consider.

- returnReason:

  If TRUE it will return a column indicating which of the `dateColumns`
  was used.

- multipleReasons:

  If TRUE multiple reasons can be returned (reasons will appear in the
  order of `dateColumns` separated by `; `), if FALSE only the first
  reason based on the order of `dateColumns` will be returned.

- keepDateColumns:

  If TRUE the returned cohort will keep columns in `dateColumns`.
