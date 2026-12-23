test_that("yearCohorts - change name", {
  skip_on_cran()

  cohort_1 <- dplyr::tibble(
    cohort_definition_id = c(1, 1, 1, 1),
    subject_id = c(1, 1, 2, 3),
    cohort_start_date = as.Date(c("2003-05-17", "2004-03-11", "1999-05-03", "2015-02-25")),
    cohort_end_date = as.Date(c("2004-03-10", "2005-07-19", "2001-06-15", "2015-04-30"))
  )

  cdm <- omock::mockCdmFromTables(tables = list("cohort" = cohort_1)) |>
    copyCdm()

  # simple example
  cdm$cohort1 <- yearCohorts(
    cohort = cdm$cohort,
    years = c(1997, 2002),
    cohortId = NULL,
    name = "cohort1"
  )
  expect_identical(
    settings(cdm$cohort1) |> dplyr::arrange(.data$cohort_definition_id),
    dplyr::tibble(
      cohort_definition_id = as.integer(1:6),
      cohort_name = paste0("cohort_1_", 1997:2002),
      target_cohort_definition_id = 1L,
      year = 1997:2002,
      target_cohort_name = "cohort_1"
    )
  )
  expect_true(all(cdm$cohort1 |> dplyr::pull("cohort_start_date") |> sort() ==
                    c("1999-05-03", "2000-01-01", "2001-01-01")))
  expect_true(all(cdm$cohort1 |> dplyr::pull("cohort_end_date") |> sort() ==
                    c("1999-12-31", "2000-12-31", "2001-06-15")))
  expect_true(all(cdm$cohort1 |> dplyr::pull("subject_id") |> sort() == c(2, 2, 2)))
  expect_true(all(cdm$cohort1 |> dplyr::pull("cohort_definition_id") |> sort() == c(3, 4, 5)))
  expect_true(all(attrition(cdm$cohort1)$reason == c(
    "Initial qualifying events", "Restrict to observations between: 1997-01-01 and 1997-12-31",
    "Initial qualifying events", "Restrict to observations between: 1998-01-01 and 1998-12-31",
    "Initial qualifying events", "Restrict to observations between: 1999-01-01 and 1999-12-31",
    "Initial qualifying events", "Restrict to observations between: 2000-01-01 and 2000-12-31",
    "Initial qualifying events", "Restrict to observations between: 2001-01-01 and 2001-12-31",
    "Initial qualifying events", "Restrict to observations between: 2002-01-01 and 2002-12-31"
  )))

  # more than 1 cohort
  cohort_1 <- dplyr::tibble(
    cohort_definition_id = c(1, 1, 1, 1, 2, 2, 2, 2, 3, 3, 3, 3),
    subject_id = c(1, 1, 2, 3, 1, 1, 1, 1, 1, 1, 2, 3),
    cohort_start_date = as.Date(c(
      "2003-05-17", "2004-03-11", "1999-05-03", "2015-02-25",
      "2001-03-24", "2001-11-28", "2002-01-30", "2002-06-13",
      "2001-08-30", "2002-01-09", "1999-06-04", "2015-01-22"
    )),
    cohort_end_date = as.Date(c(
      "2004-03-10", "2005-07-19", "2001-06-15", "2015-04-30",
      "2001-11-27", "2002-01-29", "2002-06-12", "2005-01-15",
      "2002-01-08", "2007-01-17", "2002-06-07", "2015-06-01"
    ))
  )

  cdm <- omock::mockCdmFromTables(tables = list("cohort" = cohort_1)) |>
    copyCdm()

  # all cohorts
  cdm$cohort1 <- yearCohorts(
    cohort = cdm$cohort,
    years = c(2005, 2008),
    cohortId = NULL,
    name = "cohort1"
  )
  expect_identical(
    settings(cdm$cohort1) |> dplyr::arrange(.data$cohort_definition_id),
    dplyr::tibble(
      cohort_definition_id = as.integer(1:12),
      cohort_name = c(
        "cohort_1_2005", "cohort_2_2005", "cohort_3_2005", "cohort_1_2006",
        "cohort_2_2006", "cohort_3_2006", "cohort_1_2007", "cohort_2_2007",
        "cohort_3_2007", "cohort_1_2008", "cohort_2_2008", "cohort_3_2008"
      ),
      target_cohort_definition_id = as.integer(c(1:3, 1:3, 1:3, 1:3)),
      year = as.integer(c(rep(2005, 3), rep(2006, 3), rep(2007, 3), rep(2008, 3))),
      target_cohort_name = rep(paste0("cohort_", 1:3), 4)
    )
  )
  expect_true(all(cdm$cohort1 |> dplyr::pull("cohort_start_date") |> sort() ==
                    c("2005-01-01", "2005-01-01", "2005-01-01", "2006-01-01", "2007-01-01")))
  expect_true(all(cdm$cohort1 |> dplyr::pull("cohort_end_date") |> sort() ==
                    c("2005-01-15", "2005-07-19", "2005-12-31", "2006-12-31", "2007-01-17")))
  expect_true(all(cdm$cohort1 |> dplyr::pull("subject_id") |> sort() == c(1, 1, 1, 1, 1)))
  expect_true(all(cdm$cohort1 |> dplyr::pull("cohort_definition_id") |> sort() == c(1, 2, 3, 6, 9)))
  expect_true(all(attrition(cdm$cohort1)$reason == c(
    "Initial qualifying events", "Restrict to observations between: 2005-01-01 and 2005-12-31",
    "Initial qualifying events", "Restrict to observations between: 2005-01-01 and 2005-12-31",
    "Initial qualifying events", "Restrict to observations between: 2005-01-01 and 2005-12-31",
    "Initial qualifying events", "Restrict to observations between: 2006-01-01 and 2006-12-31",
    "Initial qualifying events", "Restrict to observations between: 2006-01-01 and 2006-12-31",
    "Initial qualifying events", "Restrict to observations between: 2006-01-01 and 2006-12-31",
    "Initial qualifying events", "Restrict to observations between: 2007-01-01 and 2007-12-31",
    "Initial qualifying events", "Restrict to observations between: 2007-01-01 and 2007-12-31",
    "Initial qualifying events", "Restrict to observations between: 2007-01-01 and 2007-12-31",
    "Initial qualifying events", "Restrict to observations between: 2008-01-01 and 2008-12-31",
    "Initial qualifying events", "Restrict to observations between: 2008-01-01 and 2008-12-31",
    "Initial qualifying events", "Restrict to observations between: 2008-01-01 and 2008-12-31"
  )))
  expect_true(all(cohortCount(cdm$cohort1)$number_records == c(1, 1, 1, 0, 0, 1, 0, 0, 1, 0, 0, 0)))

  # just 1 cohort
  cdm$cohort1 <- yearCohorts(
    cohort = cdm$cohort,
    years = c(2005, 2008),
    cohortId = dplyr::ends_with("1"),
    name = "cohort1"
  )
  expect_identical(
    settings(cdm$cohort1) |> dplyr::arrange(.data$cohort_definition_id),
    dplyr::tibble(
      cohort_definition_id = as.integer(1:4),
      cohort_name = paste0("cohort_1_", 2005:2008),
      target_cohort_definition_id = as.integer(c(1, 1, 1, 1)),
      year = 2005:2008,
      target_cohort_name = rep("cohort_1", 4)
    )
  )
  expect_true(all(cdm$cohort1 |> dplyr::pull("cohort_start_date") |> sort() == c("2005-01-01")))
  expect_true(all(cdm$cohort1 |> dplyr::pull("cohort_end_date") |> sort() == c("2005-07-19")))
  expect_true(all(cdm$cohort1 |> dplyr::pull("subject_id") |> sort() == 1))
  expect_true(all(cdm$cohort1 |> dplyr::pull("cohort_definition_id") |> sort() == 1))
  expect_true(all(attrition(cdm$cohort1)$reason == c(
    "Initial qualifying events", "Restrict to observations between: 2005-01-01 and 2005-12-31",
    "Initial qualifying events", "Restrict to observations between: 2006-01-01 and 2006-12-31",
    "Initial qualifying events", "Restrict to observations between: 2007-01-01 and 2007-12-31",
    "Initial qualifying events", "Restrict to observations between: 2008-01-01 and 2008-12-31"
  )))
  expect_true(all(cohortCount(cdm$cohort1)$number_records == c(1, 0, 0, 0)))

  # unrestricted default years = c(NA, NA)
  cdm$cohort_unrestricted <- yearCohorts(
    cohort = cdm$cohort,
    cohortId = 1L,
    name = "cohort_unrestricted"
  )
  expect_identical(settings(cdm$cohort_unrestricted)$year, 1999:2015)

  # one-sided bounds: lower only, upper only, and single year
  cdm$cohort_lower <- yearCohorts(
    cohort = cdm$cohort,
    years = c(2014, NA),
    cohortId = 1L,
    name = "cohort_lower"
  )
  expect_identical(settings(cdm$cohort_lower)$year, 2014:2015)
  expect_identical(cohortCount(cdm$cohort_lower)$number_records, c(0L, 1L))

  cdm$cohort_upper <- yearCohorts(
    cohort = cdm$cohort,
    years = c(NA, 2000),
    cohortId = 1L,
    name = "cohort_upper"
  )
  expect_identical(settings(cdm$cohort_upper)$year, 1999:2000)
  expect_identical(cohortCount(cdm$cohort_upper)$number_records, c(1L, 1L))

  cdm$cohort_single <- yearCohorts(
    cohort = cdm$cohort,
    years = c(2005, 2005),
    cohortId = 1L,
    name = "cohort_single"
  )
  expect_identical(settings(cdm$cohort_single)$year, 2005L)
  expect_identical(cohortCount(cdm$cohort_single)$number_records, 1L)

  # validation errors: wrong length or inverted bounds
  expect_error(yearCohorts(cohort = cdm$cohort, years = 2005, name = "cohort1"))
  expect_error(yearCohorts(cohort = cdm$cohort, years = 2005:2007, name = "cohort1"))
  expect_error(yearCohorts(cohort = cdm$cohort, years = numeric(), name = "cohort1"))
  expect_error(yearCohorts(cohort = cdm$cohort, years = c(2008, 2005), name = "cohort1"))

  # one-sided bound outside cohort date range warns and returns empty cohort
  expect_warning(
    cdm$cohort_oor <- yearCohorts(cohort = cdm$cohort, years = c(2020, NA), cohortId = 1L, name = "cohort_oor")
  )
  expect_equal(nrow(cdm$cohort_oor |> dplyr::collect()), 0L)

  # invalid cohortId warns and returns empty cohort
  expect_warning(
    expect_warning(
      cdm$cohort_empty <- yearCohorts(cohort = cdm$cohort, years = c(2005, 2005), cohortId = 99L, name = "cohort_empty")
    )
  )
  expect_equal(nrow(cdm$cohort_empty |> dplyr::collect()), 0L)

  # empty input cohort with unrestricted years warns and returns empty cohort
  expect_warning(
    cdm$cohort_empty_in <- yearCohorts(cohort = cdm$cohort_empty, years = c(NA, NA), name = "cohort_empty_in")
  )
  expect_equal(nrow(cdm$cohort_empty_in |> dplyr::collect()), 0L)

  expect_true(sum(grepl("og", omopgenerics::listSourceTables(cdm))) == 0)

  dropCreatedTables(cdm = cdm)
})

test_that("yearCohorts - keep name", {
  skip_on_cran()

  cohort_1 <- dplyr::tibble(
    cohort_definition_id = c(1, 1, 1, 1),
    subject_id = c(1, 1, 2, 3),
    cohort_start_date = as.Date(c("2003-05-17", "2004-03-11", "1999-05-03", "2015-02-25")),
    cohort_end_date = as.Date(c("2004-03-10", "2005-07-19", "2001-06-15", "2015-04-30"))
  )

  cdm <- omock::mockCdmFromTables(tables = list("cohort" = cohort_1)) |>
    copyCdm()

  # simple example
  expect_warning(cdm$cohort <- yearCohorts(
    cohort = cdm$cohort,
    years = c(1997, 2002),
    cohortId = settings(cdm$cohort)$cohort_name
  ))
  expect_identical(
    settings(cdm$cohort) |> dplyr::arrange(.data$cohort_definition_id),
    dplyr::tibble(
      cohort_definition_id = as.integer(1:6),
      cohort_name = paste0("cohort_1_", 1997:2002),
      target_cohort_definition_id = 1L,
      year = 1997:2002,
      target_cohort_name = "cohort_1"
    )
  )
  expect_true(all(cdm$cohort |> dplyr::pull("cohort_start_date") |> sort() ==
                    c("1999-05-03", "2000-01-01", "2001-01-01")))
  expect_true(all(cdm$cohort |> dplyr::pull("cohort_end_date") |> sort() ==
                    c("1999-12-31", "2000-12-31", "2001-06-15")))
  expect_true(all(cdm$cohort |> dplyr::pull("subject_id") |> sort() == c(2, 2, 2)))
  expect_true(all(cdm$cohort |> dplyr::pull("cohort_definition_id") |> sort() == c(3, 4, 5)))
  expect_true(all(attrition(cdm$cohort)$reason == c(
    "Initial qualifying events", "Restrict to observations between: 1997-01-01 and 1997-12-31",
    "Initial qualifying events", "Restrict to observations between: 1998-01-01 and 1998-12-31",
    "Initial qualifying events", "Restrict to observations between: 1999-01-01 and 1999-12-31",
    "Initial qualifying events", "Restrict to observations between: 2000-01-01 and 2000-12-31",
    "Initial qualifying events", "Restrict to observations between: 2001-01-01 and 2001-12-31",
    "Initial qualifying events", "Restrict to observations between: 2002-01-01 and 2002-12-31"
  )))

  # more than 1 cohort
  cohort_1 <- dplyr::tibble(
    cohort_definition_id = c(1, 1, 1, 1, 2, 2, 2, 2, 3, 3, 3, 3),
    subject_id = c(1, 1, 2, 3, 1, 1, 1, 1, 1, 1, 2, 3),
    cohort_start_date = as.Date(c(
      "2003-05-17", "2004-03-11", "1999-05-03", "2015-02-25",
      "2001-03-24", "2001-11-28", "2002-01-30", "2002-06-13",
      "2001-08-30", "2002-01-09", "1999-06-04", "2015-01-22"
    )),
    cohort_end_date = as.Date(c(
      "2004-03-10", "2005-07-19", "2001-06-15", "2015-04-30",
      "2001-11-27", "2002-01-29", "2002-06-12", "2005-01-15",
      "2002-01-08", "2007-01-17", "2002-06-07", "2015-06-01"
    ))
  )

  cdm <- omock::mockCdmFromTables(tables = list("cohort" = cohort_1)) |>
    copyCdm()

  # just 1 cohort
  expect_warning(cdm$cohort <- yearCohorts(
    cohort = cdm$cohort,
    years = c(2005, 2008),
    cohortId = 1
  ))
  expect_identical(
    settings(cdm$cohort) |> dplyr::arrange(.data$cohort_definition_id),
    dplyr::tibble(
      cohort_definition_id = as.integer(1:4),
      cohort_name = paste0("cohort_1_", 2005:2008),
      target_cohort_definition_id = as.integer(c(1, 1, 1, 1)),
      year = 2005:2008,
      target_cohort_name = rep("cohort_1", 4)
    )
  )
  expect_true(all(cdm$cohort |> dplyr::pull("cohort_start_date") |> sort() == c("2005-01-01")))
  expect_true(all(cdm$cohort |> dplyr::pull("cohort_end_date") |> sort() == c("2005-07-19")))
  expect_true(all(cdm$cohort |> dplyr::pull("subject_id") |> sort() == c(1)))
  expect_true(all(cdm$cohort |> dplyr::pull("cohort_definition_id") |> sort() == c(1)))
  expect_true(all(attrition(cdm$cohort)$reason == c(
    "Initial qualifying events", "Restrict to observations between: 2005-01-01 and 2005-12-31",
    "Initial qualifying events", "Restrict to observations between: 2006-01-01 and 2006-12-31",
    "Initial qualifying events", "Restrict to observations between: 2007-01-01 and 2007-12-31",
    "Initial qualifying events", "Restrict to observations between: 2008-01-01 and 2008-12-31"
  )))
  expect_true(all(cohortCount(cdm$cohort)$number_records == c(1, 0, 0, 0)))

  expect_true(sum(grepl("og", omopgenerics::listSourceTables(cdm))) == 0)

  dropCreatedTables(cdm = cdm)
})

test_that("quarterCohorts - change name and keep name", {
  skip_on_cran()

  cohort_q <- dplyr::tibble(
    cohort_definition_id = c(1L, 1L, 1L, 2L),
    subject_id = c(1L, 2L, 3L, 1L),
    cohort_start_date = as.Date(c("2000-02-15", "2000-12-31", "1999-01-01", "2000-06-15")),
    cohort_end_date = as.Date(c("2000-08-10", "2001-01-01", "1999-12-31", "2000-07-15"))
  )

  cdm <- omock::mockCdmFromTables(tables = list("cohort" = cohort_q)) |>
    copyCdm()

  # single cohort across 2 years (includes Dec 31 / Jan 1 boundary touch)
  cdm$cohort_q1 <- quarterCohorts(
    cohort = cdm$cohort,
    years = c(2000, 2001),
    cohortId = 1L,
    name = "cohort_q1"
  )
  expect_identical(
    settings(cdm$cohort_q1) |> dplyr::arrange(.data$cohort_definition_id),
    dplyr::tibble(
      cohort_definition_id = as.integer(1:8),
      cohort_name = c(paste0("cohort_1_2000_q", 1:4), paste0("cohort_1_2001_q", 1:4)),
      target_cohort_definition_id = 1L,
      year = as.integer(c(rep(2000, 4), rep(2001, 4))),
      quarter = as.integer(rep(1:4, 2)),
      target_cohort_name = "cohort_1"
    )
  )
  expect_identical(
    cdm$cohort_q1 |> dplyr::pull("cohort_start_date") |> sort(),
    as.Date(c("2000-02-15", "2000-04-01", "2000-07-01", "2000-12-31", "2001-01-01"))
  )
  expect_identical(
    cdm$cohort_q1 |> dplyr::pull("cohort_end_date") |> sort(),
    as.Date(c("2000-03-31", "2000-06-30", "2000-08-10", "2000-12-31", "2001-01-01"))
  )
  expect_identical(cdm$cohort_q1 |> dplyr::pull("subject_id") |> sort(), c(1L, 1L, 1L, 2L, 2L))
  expect_identical(cdm$cohort_q1 |> dplyr::pull("cohort_definition_id") |> sort(), 1:5)
  expect_identical(cohortCount(cdm$cohort_q1)$number_records, c(1L, 1L, 1L, 1L, 1L, 0L, 0L, 0L))
  expect_true(all(attrition(cdm$cohort_q1)$reason == c(
    "Initial qualifying events", "Restrict to observations between: 2000-01-01 and 2000-03-31",
    "Initial qualifying events", "Restrict to observations between: 2000-04-01 and 2000-06-30",
    "Initial qualifying events", "Restrict to observations between: 2000-07-01 and 2000-09-30",
    "Initial qualifying events", "Restrict to observations between: 2000-10-01 and 2000-12-31",
    "Initial qualifying events", "Restrict to observations between: 2001-01-01 and 2001-03-31",
    "Initial qualifying events", "Restrict to observations between: 2001-04-01 and 2001-06-30",
    "Initial qualifying events", "Restrict to observations between: 2001-07-01 and 2001-09-30",
    "Initial qualifying events", "Restrict to observations between: 2001-10-01 and 2001-12-31"
  )))

  # one-sided bound (2000 to inferred max = 2001) matches explicit c(2000, 2001)
  cdm$cohort_q1_lower <- quarterCohorts(
    cohort = cdm$cohort,
    years = c(2000, NA),
    cohortId = 1L,
    name = "cohort_q1_lower"
  )
  expect_identical(settings(cdm$cohort_q1_lower), settings(cdm$cohort_q1))

  # multiple cohorts (all cohorts)
  cdm$cohort_q_all <- quarterCohorts(
    cohort = cdm$cohort,
    years = c(2000, 2000),
    cohortId = NULL,
    name = "cohort_q_all"
  )
  expect_identical(
    settings(cdm$cohort_q_all) |> dplyr::arrange(.data$cohort_definition_id),
    dplyr::tibble(
      cohort_definition_id = as.integer(1:8),
      cohort_name = c(
        "cohort_1_2000_q1", "cohort_2_2000_q1",
        "cohort_1_2000_q2", "cohort_2_2000_q2",
        "cohort_1_2000_q3", "cohort_2_2000_q3",
        "cohort_1_2000_q4", "cohort_2_2000_q4"
      ),
      target_cohort_definition_id = as.integer(rep(1:2, 4)),
      year = rep(2000L, 8),
      quarter = as.integer(rep(1:4, each = 2)),
      target_cohort_name = rep(c("cohort_1", "cohort_2"), 4)
    )
  )
  expect_identical(cohortCount(cdm$cohort_q_all)$number_records, c(1L, 0L, 1L, 1L, 1L, 1L, 1L, 0L))

  # keep name with unrestricted default years = c(NA, NA) on cohort 2 (all in 2000)
  expect_warning(cdm$cohort <- quarterCohorts(cohort = cdm$cohort, cohortId = 2L))
  expect_identical(settings(cdm$cohort)$year, rep(2000L, 4))
  expect_identical(cohortCount(cdm$cohort)$number_records, c(0L, 1L, 1L, 0L))

  # invalid inputs
  expect_error(quarterCohorts(cohort = cdm$cohort, years = 2000, name = "cohort_q_err"))
  expect_error(quarterCohorts(cohort = cdm$cohort, years = c(2001, 2000), name = "cohort_q_err"))
  expect_warning(
    expect_warning(
      cdm$cohort_q_bad_id <- quarterCohorts(cohort = cdm$cohort, years = c(2000, 2000), cohortId = 99L, name = "cohort_q_bad_id")
    )
  )
  expect_equal(nrow(cdm$cohort_q_bad_id |> dplyr::collect()), 0L)

  expect_true(sum(grepl("og", omopgenerics::listSourceTables(cdm))) == 0)

  dropCreatedTables(cdm = cdm)
})

test_that("monthCohorts - leap years, boundaries, and keep name", {
  skip_on_cran()

  cohort_m <- dplyr::tibble(
    cohort_definition_id = c(1L, 1L, 2L),
    subject_id = c(1L, 2L, 1L),
    cohort_start_date = as.Date(c("2000-01-20", "2001-02-01", "2000-11-15")),
    cohort_end_date = as.Date(c("2000-03-10", "2001-04-01", "2001-01-05"))
  )

  cdm <- omock::mockCdmFromTables(tables = list("cohort" = cohort_m)) |>
    copyCdm()

  # single cohort across leap year (2000) and non-leap year (2001)
  cdm$cohort_m1 <- monthCohorts(
    cohort = cdm$cohort,
    years = c(2000, 2001),
    cohortId = 1L,
    name = "cohort_m1"
  )
  expect_identical(
    settings(cdm$cohort_m1) |> dplyr::arrange(.data$cohort_definition_id),
    dplyr::tibble(
      cohort_definition_id = as.integer(1:24),
      cohort_name = c(
        sprintf("cohort_1_2000_%02d", 1:12),
        sprintf("cohort_1_2001_%02d", 1:12)
      ),
      target_cohort_definition_id = 1L,
      year = as.integer(c(rep(2000, 12), rep(2001, 12))),
      month = as.integer(rep(1:12, 2)),
      target_cohort_name = "cohort_1"
    )
  )
  expect_identical(
    cdm$cohort_m1 |> dplyr::pull("cohort_start_date") |> sort(),
    as.Date(c("2000-01-20", "2000-02-01", "2000-03-01", "2001-02-01", "2001-03-01", "2001-04-01"))
  )
  expect_identical(
    cdm$cohort_m1 |> dplyr::pull("cohort_end_date") |> sort(),
    as.Date(c("2000-01-31", "2000-02-29", "2000-03-10", "2001-02-28", "2001-03-31", "2001-04-01"))
  )
  expect_identical(cdm$cohort_m1 |> dplyr::pull("subject_id") |> sort(), c(1L, 1L, 1L, 2L, 2L, 2L))
  expect_identical(cdm$cohort_m1 |> dplyr::pull("cohort_definition_id") |> sort(), c(1L, 2L, 3L, 14L, 15L, 16L))

  # verify leap-day vs non-leap-day attrition strings
  att_m1 <- attrition(cdm$cohort_m1)
  expect_true("Restrict to observations between: 2000-02-01 and 2000-02-29" %in% att_m1$reason)
  expect_true("Restrict to observations between: 2001-02-01 and 2001-02-28" %in% att_m1$reason)

  # keep name on cohort 2 with upper-only bound c(NA, 2000) (spans Nov 2000 -> Jan 2001)
  expect_warning(cdm$cohort <- monthCohorts(cohort = cdm$cohort, years = c(NA, 2000), cohortId = 2L))
  expect_identical(
    cdm$cohort |> dplyr::pull("cohort_definition_id") |> sort(),
    c(11L, 12L)
  )
  expect_identical(
    cdm$cohort |> dplyr::pull("cohort_start_date") |> sort(),
    as.Date(c("2000-11-15", "2000-12-01"))
  )
  expect_identical(
    cdm$cohort |> dplyr::pull("cohort_end_date") |> sort(),
    as.Date(c("2000-11-30", "2000-12-31"))
  )

  # invalid inputs
  expect_error(monthCohorts(cohort = cdm$cohort, years = 2000, name = "cohort_m_err"))
  expect_error(monthCohorts(cohort = cdm$cohort, years = c(2001, 2000), name = "cohort_m_err"))
  expect_warning(
    expect_warning(
      cdm$cohort_m_bad_id <- monthCohorts(cohort = cdm$cohort, years = c(2000, 2000), cohortId = 99L, name = "cohort_m_bad_id")
    )
  )
  expect_equal(nrow(cdm$cohort_m_bad_id |> dplyr::collect()), 0L)

  expect_true(sum(grepl("og", omopgenerics::listSourceTables(cdm))) == 0)

  dropCreatedTables(cdm = cdm)
})

test_that("test indexes - postgres", {
  skip_on_cran()
  skip_if(!testIndexes)

  if (dbToTest == "postgres CDMConnector") {
    cdm <- omock::mockCdmFromTables(tables = list(
      my_cohort = dplyr::tibble(
        cohort_definition_id = 1L,
        subject_id = 1L,
        cohort_start_date = as.Date("2009-01-02"),
        cohort_end_date = as.Date("2009-01-03"),
        other_date = as.Date("2009-01-01")
      )
    )) |>
      copyCdm()

    con <- CDMConnector::cdmCon(cdm = cdm)

    cdm$my_cohort_y <- yearCohorts(cdm$my_cohort, years = c(2008, 2010), name = "my_cohort_y")
    expect_true(
      DBI::dbGetQuery(con, "SELECT * FROM pg_indexes WHERE tablename = 'cc_my_cohort_y';") |> dplyr::pull("indexdef") ==
        "CREATE INDEX cc_my_cohort_y_subject_id_cohort_start_date_idx ON public.cc_my_cohort_y USING btree (subject_id, cohort_start_date)"
    )

    cdm$my_cohort_q <- quarterCohorts(cdm$my_cohort, years = c(2009, 2009), name = "my_cohort_q")
    expect_true(
      DBI::dbGetQuery(con, "SELECT * FROM pg_indexes WHERE tablename = 'cc_my_cohort_q';") |> dplyr::pull("indexdef") ==
        "CREATE INDEX cc_my_cohort_q_subject_id_cohort_start_date_idx ON public.cc_my_cohort_q USING btree (subject_id, cohort_start_date)"
    )

    cdm$my_cohort_m <- monthCohorts(cdm$my_cohort, years = c(2009, 2009), name = "my_cohort_m")
    expect_true(
      DBI::dbGetQuery(con, "SELECT * FROM pg_indexes WHERE tablename = 'cc_my_cohort_m';") |> dplyr::pull("indexdef") ==
        "CREATE INDEX cc_my_cohort_m_subject_id_cohort_start_date_idx ON public.cc_my_cohort_m USING btree (subject_id, cohort_start_date)"
    )

    expect_true(sum(grepl("og", omopgenerics::listSourceTables(cdm))) == 0)

    dropCreatedTables(cdm = cdm)
  }
})
