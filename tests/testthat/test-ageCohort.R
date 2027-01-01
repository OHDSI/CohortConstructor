test_that("ageCohort - simple duckdb checks", {
  skip_on_cran()

  # create test mock ----
  cdm <- omopgenerics::cdmFromTables(
    tables = list(
      "person" = dplyr::tibble(
        "person_id" = as.integer(c(1, 2, 3, 4)),
        "gender_concept_id" = as.integer(c(8507, 8532, 8532, 8532)),
        "year_of_birth" = as.integer(c(1993, 2000, 2005, 2000)),
        "month_of_birth" = as.integer(c(4, 1, 8, 2)),
        "day_of_birth" = as.integer(c(19, 15, 20, 29)),
        "race_concept_id" = 0L,
        "ethnicity_concept_id" = 0L
      ),
      "observation_period" = dplyr::tibble(
        "observation_period_id" = as.integer(1:5),
        "person_id" = as.integer(c(1, 2, 2, 3, 4)),
        "observation_period_start_date" = as.Date(c(
          "1993-04-19", "2010-03-12", "2017-08-23", "2020-10-06", "2001-10-06"
        )),
        "observation_period_end_date" = as.Date(c(
          "2023-10-11", "2017-01-01", "2023-03-12", "2024-01-01", "2020-10-06"
        )),
        "period_type_concept_id" = 0L
      )
    ),
    cdmName = "test cohortconstructor"
  ) |>
    copyCdm()

  cdm$obs <- cdm$observation_period |>
    dplyr::transmute(
      cohort_definition_id = 1L,
      subject_id = .data$person_id,
      cohort_start_date = .data$observation_period_start_date,
      cohort_end_date = .data$observation_period_end_date
    ) |>
    dplyr::compute(name = "obs", temporary = FALSE) |>
    omopgenerics::newCohortTable()

  # check ageCohort() parity with trimAge() (years, overlapping + Inf) ----
  expect_no_error(
    cdm$obs3 <- cdm$obs |>
      trimAge(
        ageRange = list(
          c(0, Inf), c(0, 19), c(20, 39), c(40, 59), c(60, 79), c(80, Inf)
        ),
        name = "obs3"
      )
  )
  expect_no_error(
    cdm$age_coh <- ageCohort(
      cdm = cdm,
      name = "age_coh",
      ageRange = list(
        c(0, Inf), c(0, 19), c(20, 39), c(40, 59), c(60, 79), c(80, Inf)
      )
    )
  )
  expect_identical(
    settings(cdm$age_coh) |> dplyr::select("min_age", "max_age", "age_unit"),
    settings(cdm$obs3) |> dplyr::select("min_age", "max_age", "age_unit")
  )
  minVals <- c("0", "0", "20", "40", "60", "80")
  maxVals <- c("Inf", "19", "39", "59", "79", "Inf")
  for (k in seq_along(minVals)) {
    id1 <- settings(cdm$obs3) |>
      dplyr::filter(min_age == minVals[k] & max_age == maxVals[k]) |>
      dplyr::pull("cohort_definition_id")
    id2 <- settings(cdm$age_coh) |>
      dplyr::filter(min_age == minVals[k] & max_age == maxVals[k]) |>
      dplyr::pull("cohort_definition_id")
    expect_true(compareCohort(cdm$obs3, id1, cdm$age_coh, id2))
  }

  # check ageCohort() with inObservationAtMinAge = TRUE ----
  expect_no_error(
    cdm$age_entry <- ageCohort(
      cdm = cdm,
      name = "age_entry",
      ageRange = list(c(0, 19), c(20, 39)),
      inObservationAtMinAge = TRUE
    )
  )
  expect_identical(
    collectCohort(cdm$age_entry, 1),
    dplyr::tibble(
      "subject_id" = 1L,
      "cohort_start_date" = as.Date("1993-04-19"),
      "cohort_end_date" = as.Date("2013-04-18")
    )
  )
  expect_identical(
    collectCohort(cdm$age_entry, 2),
    dplyr::tibble(
      "subject_id" = c(1L, 2L, 4L),
      "cohort_start_date" = as.Date(c("2013-04-19", "2020-01-15", "2020-02-29")),
      "cohort_end_date" = as.Date(c("2023-10-11", "2023-03-12", "2020-10-06"))
    )
  )

  # check ageUnit = "days" parity between ageCohort() and trimAge() ----
  expect_no_error(
    cdm$age_days <- ageCohort(
      cdm = cdm,
      name = "age_days",
      ageRange = list(c(0, 30), c(31, 365)),
      ageUnit = "days"
    )
  )
  expect_no_error(
    cdm$trim_days <- cdm$obs |>
      trimAge(
        ageRange = list(c(0, 30), c(31, 365)),
        ageUnit = "days",
        name = "trim_days"
      )
  )
  expect_identical(
    collectCohort(cdm$age_days, 1),
    dplyr::tibble(
      "subject_id" = 1L,
      "cohort_start_date" = as.Date("1993-04-19"),
      "cohort_end_date" = as.Date("1993-05-19")
    )
  )
  expect_identical(
    collectCohort(cdm$age_days, 2),
    dplyr::tibble(
      "subject_id" = 1L,
      "cohort_start_date" = as.Date("1993-05-20"),
      "cohort_end_date" = as.Date("1994-04-19")
    )
  )
  expect_true(compareCohort(cdm$age_days, 1, cdm$trim_days, 1))
  expect_true(compareCohort(cdm$age_days, 2, cdm$trim_days, 2))

  # null and invalid argument checks ----
  expect_error(ageCohort(cdm = cdm, name = "bad_age", ageRange = NULL))
  expect_error(ageCohort(cdm = cdm, name = "bad_age", ageRange = c(Inf, Inf)))
  expect_error(ageCohort(cdm = cdm, name = "bad_age", ageRange = list(c(0, 19), c(0, 19))))

  # custom reason argument ----
  cdm$age_reason <- ageCohort(
    cdm = cdm,
    name = "age_reason",
    ageRange = c(0, 19),
    reason = "Custom age: {minAge}-{maxAge} ({ageUnit})"
  )
  expect_identical(nrow(attrition(cdm$age_reason)), 1L)
  expect_identical(
    attrition(cdm$age_reason)$reason,
    "Custom age: 0-19 (years)"
  )

  expect_true(sum(grepl("og", omopgenerics::listSourceTables(cdm))) == 0)

  dropCreatedTables(cdm = cdm)
})

test_that("ageCohort: missing year of birth", {
  skip_on_cran()

  obs <- dplyr::tibble(
    observation_period_id = 1:5,
    person_id = 1:5,
    observation_period_start_date = as.Date(c(
      "2000-06-03", "1999-04-05", "2015-01-15", "1989-12-09", "2012-03-18"
    )),
    observation_period_end_date = as.Date(c(
      "2013-06-29", "2003-06-15", "2015-10-11", "2013-12-31", "2013-02-10"
    )),
    period_type_concept_id = NA_integer_
  )

  person <- dplyr::tibble(
    person_id = 1:5,
    gender_concept_id = c(8507L, 8507L, 8507L, NA, 8507L),
    year_of_birth = c(NA, 1963L, 1986L, 1978L, 1973L),
    month_of_birth = c(8L, 1L, 3L, 11L, 3L),
    day_of_birth = c(22L, 27L, 10L, 8L, 2L),
    race_concept_id = NA_integer_,
    ethnicity_concept_id = NA_integer_
  )

  cdm <- omopgenerics::cdmFromTables(
    tables = list("observation_period" = obs, "person" = person),
    cdmName = "test missing yob"
  ) |>
    copyCdm()

  # ageCohort() drops missing year_of_birth (person 1)
  cdm$age_missing_yob <- ageCohort(cdm = cdm, name = "age_missing_yob", ageRange = c(0, 150))
  expect_false(1L %in% (cdm$age_missing_yob |> dplyr::pull("subject_id")))
  att <- attrition(cdm$age_missing_yob)
  expect_identical(nrow(att), 1L)
  expect_identical(att$number_subjects, 4L)
  expect_identical(att$excluded_subjects, 0L)

  expect_true(sum(grepl("og", omopgenerics::listSourceTables(cdm))) == 0)

  dropCreatedTables(cdm = cdm)
})

test_that("ageCohort: test indexes - postgres", {
  skip_on_cran()
  skip_if(!testIndexes)
  skip_if(dbToTest != "postgres CDMConnector")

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

  cdm$my_age_cohort <- ageCohort(cdm = cdm, name = "my_age_cohort", ageRange = list(c(0, 50)))

  expect_true(
    DBI::dbGetQuery(con, paste0("SELECT * FROM pg_indexes WHERE tablename = 'cc_my_age_cohort';")) |> dplyr::pull("indexdef") ==
      "CREATE INDEX cc_my_age_cohort_subject_id_cohort_start_date_idx ON public.cc_my_age_cohort USING btree (subject_id, cohort_start_date)"
  )

  expect_true(sum(grepl("og", omopgenerics::listSourceTables(cdm))) == 0)

  dropCreatedTables(cdm = cdm)
})

test_that("ageCohort: missing month/ day of birth, single-years, etc", {
  skip_on_cran()

  cdm <- omopgenerics::cdmFromTables(
    tables = list(
      "person" = dplyr::tibble(
        "person_id" = 1:4L,
        "gender_concept_id" = rep(8507L, 4),
        "year_of_birth" = rep(2000L, 4),
        "month_of_birth" = as.integer(c(3, NA, 3, NA)),
        "day_of_birth" = as.integer(c(3, 3, NA, NA)),
        "race_concept_id" = 0L,
        "ethnicity_concept_id" = 0L
      ),
      "observation_period" = dplyr::tibble(
        "observation_period_id" = 1:4L,
        "person_id" = 1:4L,
        "observation_period_start_date" = rep(as.Date("2010-01-01"), 4),
        "observation_period_end_date" = rep(as.Date("2015-06-01"), 4),
        "period_type_concept_id" = 0L
      )
    ),
    cdmName = "test dob imputation"
  ) |>
    copyCdm()

  # single-year range c(10, 10) tests both min_age and max_age with imputed DOBs
  cdm$age_imp <- ageCohort(cdm = cdm, name = "age_imp", ageRange = c(10, 10))
  expect_identical(
    collectCohort(cdm$age_imp, 1),
    dplyr::tibble(
      "subject_id" = 1:4L,
      "cohort_start_date" = as.Date(c("2010-03-03", "2010-01-03", "2010-03-01", "2010-01-01")),
      "cohort_end_date" = as.Date(c("2011-03-02", "2011-01-02", "2011-02-28", "2010-12-31"))
    )
  )

  # seamless transition between adjacent ranges c(11, 12) and c(13, 14) for subject 4 (DOB 2000-01-01)
  cdm$age_adj <- ageCohort(
    cdm = cdm,
    name = "age_adj",
    ageRange = list(c(11, 12), c(13, 14))
  )
  expect_identical(
    collectCohort(cdm$age_adj, 1) |> dplyr::filter(.data$subject_id == 4L),
    dplyr::tibble(
      "subject_id" = 4L,
      "cohort_start_date" = as.Date("2011-01-01"),
      "cohort_end_date" = as.Date("2012-12-31")
    )
  )
  expect_identical(
    collectCohort(cdm$age_adj, 2) |> dplyr::filter(.data$subject_id == 4L),
    dplyr::tibble(
      "subject_id" = 4L,
      "cohort_start_date" = as.Date("2013-01-01"),
      "cohort_end_date" = as.Date("2014-12-31")
    )
  )

  expect_true(sum(grepl("og", omopgenerics::listSourceTables(cdm))) == 0)
  dropCreatedTables(cdm = cdm)
})

test_that("ageCohort: empty cohorts and attrition", {
  skip_on_cran()

  # person 1 has 3 obs periods; person 2 has no obs period at all
  cdm <- omopgenerics::cdmFromTables(
    tables = list(
      "person" = dplyr::tibble(
        "person_id" = c(1L, 2L),
        "gender_concept_id" = c(8507L, 8532L),
        "year_of_birth" = c(2000L, 2000L),
        "month_of_birth" = c(6L, 6L),
        "day_of_birth" = c(1L, 1L),
        "race_concept_id" = 0L,
        "ethnicity_concept_id" = 0L
      ),
      "observation_period" = dplyr::tibble(
        "observation_period_id" = 1:3L,
        "person_id" = rep(1L, 3),
        "observation_period_start_date" = as.Date(c("2008-01-01", "2009-01-01", "2010-01-01")),
        "observation_period_end_date" = as.Date(c("2008-06-01", "2009-06-01", "2010-06-01")),
        "period_type_concept_id" = 0L
      )
    ),
    cdmName = "test edge cases"
  ) |>
    copyCdm()

  # multiple obs periods + person with no obs period
  cdm$age_multi <- ageCohort(cdm = cdm, name = "age_multi", ageRange = c(0, 150))
  expect_identical(omopgenerics::cohortCount(cdm$age_multi)$number_records, 3L)
  expect_identical(omopgenerics::cohortCount(cdm$age_multi)$number_subjects, 1L)
  att <- omopgenerics::attrition(cdm$age_multi)
  expect_identical(nrow(att), 1L)
  expect_identical(att$reason_id, 1L)
  expect_identical(att$reason, "Age requirement: 0 to 150 years")
  expect_identical(att$number_records, 3L)
  expect_identical(att$number_subjects, 1L)
  expect_identical(att$excluded_records, 0L)
  expect_identical(att$excluded_subjects, 0L)

  # all cohorts empty (0 qualifying records)
  cdm$age_empty <- ageCohort(
    cdm = cdm,
    name = "age_empty",
    ageRange = list(c(0, 1), c(155, 200))
  )
  expect_true(all(omopgenerics::cohortCount(cdm$age_empty)$number_records == 0L))
  expect_identical(nrow(omopgenerics::settings(cdm$age_empty)), 2L)
  attEmpty <- omopgenerics::attrition(cdm$age_empty)
  expect_identical(nrow(attEmpty), 2L)
  expect_true(all(attEmpty$number_records == 0L))
  expect_true(all(attEmpty$number_subjects == 0L))

  expect_true(sum(grepl("og", omopgenerics::listSourceTables(cdm))) == 0)
  dropCreatedTables(cdm = cdm)
})

test_that("ageCohort: expected input errors", {
  skip_on_cran()

  cdm <- omopgenerics::cdmFromTables(
    tables = list(
      "person" = dplyr::tibble(
        "person_id" = 1L,
        "gender_concept_id" = 8507L,
        "year_of_birth" = 2000L,
        "month_of_birth" = 1L,
        "day_of_birth" = 1L,
        "race_concept_id" = 0L,
        "ethnicity_concept_id" = 0L
      ),
      "observation_period" = dplyr::tibble(
        "observation_period_id" = 1L,
        "person_id" = 1L,
        "observation_period_start_date" = as.Date("2010-01-01"),
        "observation_period_end_date" = as.Date("2015-01-01"),
        "period_type_concept_id" = 0L
      )
    ),
    cdmName = "test errors"
  ) |>
    copyCdm()

  expect_error(ageCohort(cdm = "not_a_cdm", name = "c"))
  expect_error(ageCohort(cdm = cdm, name = "c", ageRange = c(-2, 1)))
  expect_error(ageCohort(cdm = cdm, name = "c", ageRange = c(0, -1)))
  expect_error(ageCohort(cdm = cdm, name = "c", ageRange = c(10, 5)))
  expect_error(ageCohort(cdm = cdm, name = "c", ageRange = c(0.5, 10)))
  expect_error(ageCohort(cdm = cdm, name = "c", ageRange = c(NA_real_, 10)))
  expect_error(ageCohort(cdm = cdm, name = "c", ageRange = c(10)))
  expect_error(ageCohort(cdm = cdm, name = "c", ageUnit = c("years", "days")))
  expect_error(ageCohort(cdm = cdm, name = "c", inObservationAtMinAge = "yes"))
  expect_error(ageCohort(cdm = cdm, name = "c", cohortName = c("a", "b"), ageRange = c(0, 10)))

  # missing required CDM tables
  cdmNoPerson <- cdm
  cdmNoPerson$person <- NULL
  expect_error(ageCohort(cdm = cdmNoPerson, name = "c"))

  cdmNoObs <- cdm
  cdmNoObs$observation_period <- NULL
  expect_error(ageCohort(cdm = cdmNoObs, name = "c"))

  dropCreatedTables(cdm = cdm)
})
