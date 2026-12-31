test_that("observationPeriodCohort - simple duckdb checks", {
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

  # default unbounded observationPeriodCohort() ----
  expect_no_error(
    cdm$obs <- observationPeriodCohort(
      cdm = cdm,
      name = "obs"
    )
  )
  expect_identical(
    collectCohort(cdm$obs, 1),
    dplyr::tibble(
      "subject_id" = as.integer(c(1, 2, 2, 3, 4)),
      "cohort_start_date" = as.Date(c(
        "1993-04-19", "2010-03-12", "2017-08-23", "2020-10-06", "2001-10-06"
      )),
      "cohort_end_date" = as.Date(c(
        "2023-10-11", "2017-01-01", "2023-03-12", "2024-01-01", "2020-10-06"
      ))
    )
  )
  expect_identical(
    settings(cdm$obs),
    dplyr::tibble(
      "cohort_definition_id" = 1L,
      "cohort_name" = "observation_period_0",
      "start_date" = as.Date(NA),
      "end_date" = as.Date(NA),
      "min_prior_observation" = 0L
    )
  )
  att <- attrition(cdm$obs)
  expect_identical(nrow(att), 1L)
  expect_identical(att$reason_id, 1L)
  expect_identical(
    att$reason,
    "Observation period (any to any), min prior observation: 0 days"
  )
  expect_identical(att$number_records, 5L)
  expect_identical(att$number_subjects, 4L)
  expect_identical(att$excluded_records, 0L)
  expect_identical(att$excluded_subjects, 0L)

  # bounded dateRange (both bounds) + parity with trimToDateRange() ----
  expect_no_error(
    cdm$obs_range <- observationPeriodCohort(
      cdm = cdm,
      name = "obs_range",
      dateRange = as.Date(c("2015-01-01", "2020-01-01"))
    )
  )
  expect_identical(
    collectCohort(cdm$obs_range, 1),
    dplyr::tibble(
      "subject_id" = as.integer(c(1, 2, 2, 4)),
      "cohort_start_date" = as.Date(c(
        "2015-01-01", "2015-01-01", "2017-08-23", "2015-01-01"
      )),
      "cohort_end_date" = as.Date(c(
        "2020-01-01", "2017-01-01", "2020-01-01", "2020-01-01"
      ))
    )
  )
  expect_identical(
    settings(cdm$obs_range),
    dplyr::tibble(
      "cohort_definition_id" = 1L,
      "cohort_name" = "observation_period_0",
      "start_date" = as.Date("2015-01-01"),
      "end_date" = as.Date("2020-01-01"),
      "min_prior_observation" = 0L
    )
  )
  # single-line attrition even with dateRange
  attRange <- attrition(cdm$obs_range)
  expect_identical(nrow(attRange), 1L)
  expect_identical(
    attRange$reason,
    "Observation period (2015-01-01 to 2020-01-01), min prior observation: 0 days"
  )
  expect_identical(attRange$number_records, 4L)
  expect_identical(attRange$number_subjects, 3L)
  expect_identical(attRange$excluded_records, 0L)
  expect_identical(attRange$excluded_subjects, 0L)

  # parity with trimToDateRange()
  cdm$obs_trim <- cdm$obs |>
    trimToDateRange(
      dateRange = as.Date(c("2015-01-01", "2020-01-01")),
      name = "obs_trim"
    )
  expect_true(compareCohort(cdm$obs_range, 1, cdm$obs_trim, 1))

  # one-sided lower bound ----
  expect_no_error(
    cdm$obs_lower <- observationPeriodCohort(
      cdm = cdm,
      name = "obs_lower",
      dateRange = as.Date(c("2018-01-01", NA))
    )
  )
  expect_identical(
    collectCohort(cdm$obs_lower, 1),
    dplyr::tibble(
      "subject_id" = as.integer(c(1, 2, 3, 4)),
      "cohort_start_date" = as.Date(c(
        "2018-01-01", "2018-01-01", "2020-10-06", "2018-01-01"
      )),
      "cohort_end_date" = as.Date(c(
        "2023-10-11", "2023-03-12", "2024-01-01", "2020-10-06"
      ))
    )
  )
  expect_identical(settings(cdm$obs_lower)$start_date, as.Date("2018-01-01"))
  expect_identical(settings(cdm$obs_lower)$end_date, as.Date(NA))
  expect_identical(nrow(attrition(cdm$obs_lower)), 1L)
  expect_identical(
    attrition(cdm$obs_lower)$reason,
    "Observation period (2018-01-01 to any), min prior observation: 0 days"
  )

  # one-sided upper bound ----
  expect_no_error(
    cdm$obs_upper <- observationPeriodCohort(
      cdm = cdm,
      name = "obs_upper",
      dateRange = as.Date(c(NA, "2015-01-01"))
    )
  )
  expect_identical(
    collectCohort(cdm$obs_upper, 1),
    dplyr::tibble(
      "subject_id" = as.integer(c(1, 2, 4)),
      "cohort_start_date" = as.Date(c(
        "1993-04-19", "2010-03-12", "2001-10-06"
      )),
      "cohort_end_date" = as.Date(c(
        "2015-01-01", "2015-01-01", "2015-01-01"
      ))
    )
  )
  expect_identical(settings(cdm$obs_upper)$start_date, as.Date(NA))
  expect_identical(settings(cdm$obs_upper)$end_date, as.Date("2015-01-01"))
  expect_identical(nrow(attrition(cdm$obs_upper)), 1L)
  expect_identical(
    attrition(cdm$obs_upper)$reason,
    "Observation period (any to 2015-01-01), min prior observation: 0 days"
  )

  # multiple minPriorObservation values + parity with trimPriorObservation() ----
  expect_no_error(
    cdm$obs_prior <- observationPeriodCohort(
      cdm = cdm,
      name = "obs_prior",
      minPriorObservation = c(0, 365, 3000)
    )
  )
  expect_identical(
    settings(cdm$obs_prior),
    dplyr::tibble(
      "cohort_definition_id" = 1:3L,
      "cohort_name" = c(
        "observation_period_0",
        "observation_period_365",
        "observation_period_3000"
      ),
      "start_date" = as.Date(rep(NA, 3)),
      "end_date" = as.Date(rep(NA, 3)),
      "min_prior_observation" = c(0L, 365L, 3000L)
    )
  )
  attPrior <- attrition(cdm$obs_prior)
  expect_identical(nrow(attPrior), 3L)
  expect_identical(
    attPrior$reason,
    c(
      "Observation period (any to any), min prior observation: 0 days",
      "Observation period (any to any), min prior observation: 365 days",
      "Observation period (any to any), min prior observation: 3000 days"
    )
  )

  cdm$obs_trim_prior <- cdm$obs |>
    trimPriorObservation(
      minPriorObservation = c(0, 365, 3000),
      name = "obs_trim_prior"
    )
  for (val in c(0L, 365L, 3000L)) {
    id1 <- settings(cdm$obs_prior) |>
      dplyr::filter(.data$min_prior_observation == val) |>
      dplyr::pull("cohort_definition_id")
    id2 <- settings(cdm$obs_trim_prior) |>
      dplyr::filter(.data$min_prior_observation == val) |>
      dplyr::pull("cohort_definition_id")
    expect_true(compareCohort(cdm$obs_prior, id1, cdm$obs_trim_prior, id2))
  }

  # minPriorObservation combined with dateRange (counted from obs_start, not dateRange[1]) ----
  expect_no_error(
    cdm$obs_prior_range <- observationPeriodCohort(
      cdm = cdm,
      name = "obs_prior_range",
      dateRange = as.Date(c("2015-01-01", "2020-01-01")),
      minPriorObservation = c(0, 365)
    )
  )
  expect_identical(
    collectCohort(cdm$obs_prior_range, 1),
    dplyr::tibble(
      "subject_id" = as.integer(c(1, 2, 2, 4)),
      "cohort_start_date" = as.Date(c(
        "2015-01-01", "2015-01-01", "2017-08-23", "2015-01-01"
      )),
      "cohort_end_date" = as.Date(c(
        "2020-01-01", "2017-01-01", "2020-01-01", "2020-01-01"
      ))
    )
  )
  expect_identical(
    collectCohort(cdm$obs_prior_range, 2),
    dplyr::tibble(
      "subject_id" = as.integer(c(1, 2, 2, 4)),
      "cohort_start_date" = as.Date(c(
        "2015-01-01", "2015-01-01", "2018-08-23", "2015-01-01"
      )),
      "cohort_end_date" = as.Date(c(
        "2020-01-01", "2017-01-01", "2020-01-01", "2020-01-01"
      ))
    )
  )

  # custom cohortName and reason ----
  cdm$obs_custom <- observationPeriodCohort(
    cdm = cdm,
    name = "obs_custom",
    dateRange = as.Date(c("2015-01-01", "2020-01-01")),
    minPriorObservation = c(0, 365),
    cohortName = c("obs_none", "obs_1yr"),
    reason = "Custom ({startDate}..{endDate}) prior={minPriorObservation}d"
  )
  expect_identical(
    settings(cdm$obs_custom)$cohort_name,
    c("obs_none", "obs_1yr")
  )
  expect_identical(nrow(attrition(cdm$obs_custom)), 2L)
  expect_identical(
    attrition(cdm$obs_custom)$reason,
    c(
      "Custom (2015-01-01..2020-01-01) prior=0d",
      "Custom (2015-01-01..2020-01-01) prior=365d"
    )
  )

  expect_true(sum(grepl("og", omopgenerics::listSourceTables(cdm))) == 0)

  dropCreatedTables(cdm = cdm)
})

test_that("observationPeriodCohort: empty cohorts, NA dates, and edge cases", {
  skip_on_cran()

  # person 1 has 2 valid obs periods; person 2 has NA start/end; person 3 has no obs period
  cdm <- omopgenerics::cdmFromTables(
    tables = list(
      "person" = dplyr::tibble(
        "person_id" = 1:3L,
        "gender_concept_id" = rep(8507L, 3),
        "year_of_birth" = rep(2000L, 3),
        "month_of_birth" = rep(1L, 3),
        "day_of_birth" = rep(1L, 3),
        "race_concept_id" = 0L,
        "ethnicity_concept_id" = 0L
      ),
      "observation_period" = dplyr::tibble(
        "observation_period_id" = 1:4L,
        "person_id" = c(1L, 1L, 2L, 2L),
        "observation_period_start_date" = as.Date(c(
          "2008-01-01", "2010-01-01", NA, "2012-01-01"
        )),
        "observation_period_end_date" = as.Date(c(
          "2008-06-01", "2010-06-01", "2011-06-01", NA
        )),
        "period_type_concept_id" = 0L
      )
    ),
    cdmName = "test obs edge cases"
  ) |>
    copyCdm()

  # drops NA start/end dates and excludes person with no obs period
  cdm$obs_valid <- observationPeriodCohort(cdm = cdm, name = "obs_valid")
  expect_identical(omopgenerics::cohortCount(cdm$obs_valid)$number_records, 2L)
  expect_identical(omopgenerics::cohortCount(cdm$obs_valid)$number_subjects, 1L)
  expect_false(2L %in% (cdm$obs_valid |> dplyr::pull("subject_id")))
  expect_false(3L %in% (cdm$obs_valid |> dplyr::pull("subject_id")))

  # dateRange outside all observation periods -> empty cohorts with single-line attrition each
  cdm$obs_empty <- observationPeriodCohort(
    cdm = cdm,
    name = "obs_empty",
    dateRange = as.Date(c("2030-01-01", "2035-01-01")),
    minPriorObservation = c(0, 365)
  )
  expect_true(all(omopgenerics::cohortCount(cdm$obs_empty)$number_records == 0L))
  expect_true(all(omopgenerics::cohortCount(cdm$obs_empty)$number_subjects == 0L))
  expect_identical(nrow(omopgenerics::settings(cdm$obs_empty)), 2L)
  attEmpty <- omopgenerics::attrition(cdm$obs_empty)
  expect_identical(nrow(attEmpty), 2L)
  expect_true(all(attEmpty$number_records == 0L))
  expect_true(all(attEmpty$number_subjects == 0L))

  # minPriorObservation exceeding all period lengths -> empty cohort
  cdm$obs_empty_prior <- observationPeriodCohort(
    cdm = cdm,
    name = "obs_empty_prior",
    minPriorObservation = 3650L
  )
  expect_identical(omopgenerics::cohortCount(cdm$obs_empty_prior)$number_records, 0L)
  expect_identical(omopgenerics::cohortCount(cdm$obs_empty_prior)$number_subjects, 0L)

  expect_true(sum(grepl("og", omopgenerics::listSourceTables(cdm))) == 0)

  dropCreatedTables(cdm = cdm)
})

test_that("observationPeriodCohort: expected input errors", {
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
    cdmName = "test obs errors"
  ) |>
    copyCdm()

  expect_error(observationPeriodCohort(cdm = "not_a_cdm", name = "c"))
  expect_error(observationPeriodCohort(cdm = cdm, name = "c", dateRange = as.Date("2015-01-01")))
  expect_error(observationPeriodCohort(cdm = cdm, name = "c", dateRange = as.Date(c("2020-01-01", "2015-01-01"))))
  expect_error(observationPeriodCohort(cdm = cdm, name = "c", dateRange = c("2015-01-01", "2020-01-01")))
  expect_error(observationPeriodCohort(cdm = cdm, name = "c", minPriorObservation = -1))
  expect_error(observationPeriodCohort(cdm = cdm, name = "c", minPriorObservation = 10.5))
  expect_error(observationPeriodCohort(cdm = cdm, name = "c", minPriorObservation = NA_real_))
  expect_error(observationPeriodCohort(cdm = cdm, name = "c", minPriorObservation = NULL))
  expect_error(observationPeriodCohort(cdm = cdm, name = "c", minPriorObservation = integer()))
  expect_error(observationPeriodCohort(cdm = cdm, name = "c", minPriorObservation = c(0, 0)))
  expect_error(observationPeriodCohort(cdm = cdm, name = "c", cohortName = c("a", "b")))
  expect_error(observationPeriodCohort(cdm = cdm, name = "c", cohortName = 1L))
  expect_error(observationPeriodCohort(cdm = cdm, name = "c", reason = c("r1", "r2")))

  # missing required CDM table
  cdmNoObs <- cdm
  cdmNoObs$observation_period <- NULL
  expect_error(observationPeriodCohort(cdm = cdmNoObs, name = "c"))

  dropCreatedTables(cdm = cdm)
})

test_that("observationPeriodCohort: test indexes - postgres", {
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

  cdm$my_obs_cohort <- observationPeriodCohort(
    cdm = cdm,
    name = "my_obs_cohort",
    minPriorObservation = c(0, 365)
  )

  expect_true(
    DBI::dbGetQuery(con, paste0("SELECT * FROM pg_indexes WHERE tablename = 'cc_my_obs_cohort';")) |> dplyr::pull("indexdef") ==
      "CREATE INDEX cc_my_obs_cohort_subject_id_cohort_start_date_idx ON public.cc_my_obs_cohort USING btree (subject_id, cohort_start_date)"
  )

  expect_true(sum(grepl("og", omopgenerics::listSourceTables(cdm))) == 0)

  dropCreatedTables(cdm = cdm)
})
