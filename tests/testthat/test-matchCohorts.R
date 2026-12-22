test_that("matchCohorts runs without errors", {
  skip_on_cran()

  cdm <- omock::mockPerson(nPerson = 100) |>
    omock::mockObservationPeriod() |>
    omock::mockCohort(name = "cohort1", numberCohorts = 2) |>
    omock::mockCohort(name = "cohort2", numberCohorts = 2) |>
    copyCdm()

  expect_no_error(a <- matchCohorts(cohort = cdm$cohort1,
                                    name = "new_cohort",
                                    ratio = 1))

  expect_no_error(a <- matchCohorts(cohort = cdm$cohort2,
                                    name = "new_cohort"))

  expect_no_error(matchCohorts(cohort = cdm$cohort2,
                               name = "new_cohort",
                               ratio = 3))

  expect_no_error(matchCohorts(cohort = cdm$cohort2,
                               name = "new_cohort",
                               ratio = Inf))

  expect_no_error(a <- matchCohorts(cohort = cdm$cohort2,
                                    name = "new_cohort",
                                    cohortId = c(1, 2),
                                    ratio = 2))
  expect_true(nrow(settings(a)) == 4)

  expect_no_error(c <- matchCohorts(cohort = cdm$cohort2,
                                    name = "new_cohort",
                                    cohortId = dplyr::ends_with("_1"),
                                    ratio = 2))
  expect_true(nrow(settings(c)) == 2)

  # empty set
  cdm <- omopgenerics::emptyCohortTable(cdm, name = "cohort")
  expect_warning(empty_cohort <- matchCohorts(cohort = cdm$cohort, name = "empty_cohort"))
  expect_identical(cdm$cohort |> dplyr::collect(), empty_cohort |> dplyr::collect())

  # expect errors
  expect_error(matchCohorts(cohort = dplyr::tibble()))
  expect_error(matchCohorts(cohort = cdm$cases, ratio = -0.5))

  expect_true(sum(grepl("og", omopgenerics::listSourceTables(cdm))) == 0)

  dropCreatedTables(cdm = cdm)
})

test_that("matchCohorts, no duplicated people within a cohort", {
  skip_on_cran()

  cdm <- omock::mockPerson(nPerson = 100) |>
    omock::mockObservationPeriod() |>
    omock::mockCohort(name = "cohort1") |>
    omock::mockCohort(name = "cohort2") |>
    copyCdm()

  # one record per person
  expect_warning(cdm$cohort1 <- cdm$cohort1 |>
                   CohortConstructor::requireIsFirstEntry())
  expect_warning(cdm$cohort2 <- cdm$cohort2 |>
                   CohortConstructor::requireIsFirstEntry())

  cdm$new_cohort <- matchCohorts(cohort = cdm$cohort1,
                                 name = "new_cohort",
                                 ratio = 1)

  p1 <- cdm$new_cohort |>
    dplyr::filter(cohort_definition_id == 1) |>
    dplyr::select(subject_id) |>
    dplyr::pull()
  expect_true(anyDuplicated(p1) == 0L)

  cdm$cohort2 <- cdm$cohort2 |>
    dplyr::group_by(subject_id) |>
    dplyr::filter(dplyr::n() == 1) |>
    dplyr::ungroup() |>
    dplyr::compute(temporary = FALSE, name = "cohort2")

  cdm$new_cohort <- matchCohorts(cohort = cdm$cohort2,
                                 name = "new_cohort",
                                 ratio = 5)
  p1 <- cdm$new_cohort |>
    dplyr::filter(cohort_definition_id == 2) |>
    dplyr::select(subject_id) |>
    dplyr::pull()

  expect_true(anyDuplicated(p1) == 0L)

  expect_true(sum(grepl("og", omopgenerics::listSourceTables(cdm))) == 0)

  dropCreatedTables(cdm = cdm)
})

test_that("check that we obtain expected result when ratio is 1", {
  skip_on_cran()

  cdm <- omock::mockPerson(nPerson = 100) |>
    omock::mockObservationPeriod() |>
    omock::mockCohort(name = "cohort2", numberCohorts = 2) |>
    copyCdm()

  # Number of counts for the initial cohorts are the same as in the matched cohorts
  matched_cohorts <- matchCohorts(cohort = cdm$cohort2,
                                  name = "new_cohort",
                                  ratio = 1)

  expect_true(nrow(omopgenerics::cohortCount(matched_cohorts) |>
                     dplyr::left_join(omopgenerics::settings(matched_cohorts),
                                      by = "cohort_definition_id") |>
                     dplyr::filter(stringr::str_detect(cohort_name, "cohort_1")) |>
                     dplyr::select("number_records") |>
                     dplyr::distinct()) == 1)

  expect_true(nrow(omopgenerics::cohortCount(matched_cohorts) |>
                     dplyr::left_join(omopgenerics::settings(matched_cohorts),
                                      by = "cohort_definition_id") |>
                     dplyr::filter(stringr::str_detect(cohort_name, "cohort_2")) |>
                     dplyr::select("number_records") |>
                     dplyr::distinct()) == 1)

  # Everybody has a match
  n <- matched_cohorts |>
    dplyr::summarise(n = max(.data$cohort_definition_id, na.rm = TRUE) / 2) |>
    dplyr::pull()

  cohorts <- matched_cohorts |>
    dplyr::select("person_id" = "subject_id", "cohort_definition_id") |>
    dplyr::inner_join(
      cdm$person |>
        dplyr::select("person_id", "gender_concept_id", "year_of_birth"),
      by = "person_id"
    )

  expect_true(sum(grepl("og", omopgenerics::listSourceTables(cdm))) == 0)

  dropCreatedTables(cdm = cdm)
})

test_that("test exactMatchingCohort with a ratio bigger than 1", {
  skip_on_cran()

  cdm <- omopgenerics::cdmFromTables(
    tables = list(
      person = dplyr::tibble(
        person_id = 1:12L,
        gender_concept_id = 8532L,
        year_of_birth = 1980L,
        race_concept_id = 0L,
        ethnicity_concept_id = 0L
      ),
      observation_period = dplyr::tibble(
        "observation_period_id" = 1:12L,
        "person_id" = 1:12L,
        "observation_period_start_date" = as.Date(rep("1984-01-01", 12)),
        "observation_period_end_date"   = as.Date(rep("2021-01-01", 12)),
        "period_type_concept_id"        = 44814724L
      ),
      condition_occurrence = dplyr::tibble(
        condition_occurrence_id = 1:12L,
        person_id = 1:12L,
        "condition_concept_id" = as.integer(c(317009, 317009, 4266367, 4266367, rep(1, 8))),
        "condition_start_date" = as.Date(c("2017-10-30", "2003-01-04", "2014-12-15",
                                           "2010-09-09", "2004-08-26", "1985-03-31",
                                           "1985-03-13", "1985-07-11", "1983-11-07",
                                           "2020-01-13", "2005-05-05", "2006-06-06")),
        "condition_end_date"   = as.Date(c("2017-11-01", "2003-01-05", "2014-12-16",
                                           "2010-09-10", "2004-08-27", "1985-04-01",
                                           "1985-03-14", "1985-07-12", "1983-11-08",
                                           "2020-01-14", "2005-05-06", "2006-06-07")),
        "condition_type_concept_id" = 32020L
      )
    ),
    cdmName = "mock",
    cohortTables = list(
      cohort = dplyr::tibble(
        cohort_definition_id = as.integer(c(1, 1, 2, 2)),
        subject_id = as.integer(c(1, 2, 3, 4)),
        cohort_start_date = as.Date(c("2017-10-30", "2003-01-04", "2014-12-15", "2010-09-09")),
        cohort_end_date = rep(as.Date("2021-01-01"), 4)
      )
    )
  ) |>
    copyCdm()

  cdm$new_cohort <- matchCohorts(cohort = cdm$cohort,
                                 name = "new_cohort",
                                 ratio = 4)

  expect_true(
    cdm[["new_cohort"]] |>
      cohortCount() |>
      dplyr::filter(.data$cohort_definition_id %in% omopgenerics::getCohortId(
        cdm$new_cohort, "cohort_1_sampled"
      )) |>
      dplyr::pull("number_subjects") |>
      sum() == 2
  )
  expect_true(
    cdm[["new_cohort"]] |>
      cohortCount() |>
      dplyr::filter(.data$cohort_definition_id %in% omopgenerics::getCohortId(
        cdm$new_cohort, "cohort_1_matched"
      )) |>
      dplyr::pull("number_subjects") |>
      sum() == 8
  )
  expect_true(
    cdm[["new_cohort"]] |>
      cohortCount() |>
      dplyr::filter(.data$cohort_definition_id %in% omopgenerics::getCohortId(
        cdm$new_cohort, "cohort_2_sampled"
      )) |>
      dplyr::pull("number_subjects") |>
      sum() == 2
  )
  expect_true(
    cdm[["new_cohort"]] |>
      cohortCount() |>
      dplyr::filter(.data$cohort_definition_id %in% omopgenerics::getCohortId(
        cdm$new_cohort, "cohort_2_matched"
      )) |>
      dplyr::pull("number_subjects") |>
      sum() == 8
  )

  matchedDates <- cdm[["new_cohort"]] |>
    dplyr::collect() |>
    dplyr::inner_join(omopgenerics::settings(cdm[["new_cohort"]]), by = "cohort_definition_id") |>
    dplyr::filter(.data$match_status == "control") |>
    dplyr::pull("cohort_start_date")
  expect_true(all(matchedDates %in% as.Date(c("2017-10-30", "2003-01-04", "2014-12-15", "2010-09-09"))))

  expect_true(sum(grepl("og", omopgenerics::listSourceTables(cdm))) == 0)

  dropCreatedTables(cdm = cdm)
})

test_that("matching keeps cohorts with the same demographics separate", {
  skip_on_cran()

  cdm <- omopgenerics::cdmFromTables(
    tables = list(
      person = dplyr::tibble(
        person_id = 1:6L,
        gender_concept_id = 8532L,
        year_of_birth = 1980L,
        race_concept_id = 0L,
        ethnicity_concept_id = 0L
      ),
      observation_period = dplyr::tibble(
        observation_period_id = 1:6L,
        person_id = 1:6L,
        observation_period_start_date = as.Date("1990-01-01"),
        observation_period_end_date = as.Date("2021-01-01"),
        period_type_concept_id = 44814724L
      )
    ),
    cohortTables = list(
      cohort = dplyr::tibble(
        cohort_definition_id = c(10L, 20L, 20L, 20L),
        subject_id = 1:4L,
        cohort_start_date = as.Date(c("2000-01-01", rep("2010-01-01", 3))),
        cohort_end_date = as.Date("2021-01-01")
      )
    ),
    cdmName = "mock"
  ) |>
    copyCdm()

  matched <- matchCohorts(
    cdm$cohort,
    name = "new_cohort",
    ratio = Inf
  )
  controls <- matched |>
    dplyr::collect() |>
    dplyr::inner_join(settings(matched), by = "cohort_definition_id") |>
    dplyr::filter(.data$match_status == "control")

  first <- controls |> dplyr::filter(.data$target_cohort_id == 10L)
  second <- controls |> dplyr::filter(.data$target_cohort_id == 20L)
  expect_setequal(first$subject_id, 2:6L)
  expect_setequal(second$subject_id, c(1L, 5L, 6L))
  expect_equal(first$cohort_start_date, rep(as.Date("2000-01-01"), 5))
  expect_equal(second$cohort_start_date, rep(as.Date("2010-01-01"), 3))

  expect_true(sum(grepl("og", omopgenerics::listSourceTables(cdm))) == 0)
  dropCreatedTables(cdm = cdm)
})

test_that("matching preserves individual target records and observation periods", {
  skip_on_cran()

  cdm <- omopgenerics::cdmFromTables(
    tables = list(
      person = dplyr::tibble(
        person_id = 1:12L, gender_concept_id = 8532L,
        year_of_birth = 1980L, race_concept_id = 0L, ethnicity_concept_id = 0L
      ),
      observation_period = dplyr::tibble(
        observation_period_id = 1:13L,
        person_id = c(1:12L, 3L),
        observation_period_start_date = as.Date(c(rep("1990-01-01", 12), "2004-01-01")),
        observation_period_end_date = as.Date(c(
          "2025-01-01", "2025-01-01", "2003-01-01", rep("2025-01-01", 5),
          "1999-01-01", rep("2025-01-01", 3), "2025-01-01"
        )),
        period_type_concept_id = 44814724L
      )
    ),
    cohortTables = list(
      cohort = dplyr::tibble(
        cohort_definition_id = 1L,
        subject_id = c(1L, 1L, 2L),
        cohort_start_date = as.Date(c("2001-01-01", "2010-01-01", "2005-01-01")),
        cohort_end_date = cohort_start_date + 1L
      )
    ),
    cdmName = "mock"
  ) |>
    copyCdm()

  matched <- matchCohorts(cdm$cohort, name = "new_cohort", ratio = Inf)
  expect_setequal(colnames(matched), c(omopgenerics::cohortColumns("cohort"), "cluster_id"))
  records <- matched |>
    dplyr::collect() |>
    dplyr::inner_join(settings(matched), by = "cohort_definition_id")
  targets <- records |> dplyr::filter(.data$match_status == "target")
  controls <- records |> dplyr::filter(.data$match_status == "control")
  expect_equal(nrow(targets), 3L)
  expect_equal(dplyr::n_distinct(targets$cluster_id), 3L)
  expect_setequal(controls$subject_id, c(3:8L, 10:12L))
  expect_equal(nrow(controls), 9L)
  pairs <- controls |>
    dplyr::inner_join(
      targets |> dplyr::select("cluster_id", "target_date" = "cohort_start_date"),
      by = "cluster_id"
    )
  expect_equal(pairs$cohort_start_date, pairs$target_date)
  expect_setequal(controls$cluster_id, targets$cluster_id)
  observed <- controls |>
    dplyr::inner_join(
      cdm$observation_period |> dplyr::collect(),
      by = c("subject_id" = "person_id"), relationship = "many-to-many"
    ) |>
    dplyr::filter(
      .data$cohort_start_date >= .data$observation_period_start_date,
      .data$cohort_start_date <= .data$observation_period_end_date
    )
  expect_equal(nrow(observed), nrow(controls))
  expect_equal(observed$cohort_end_date, observed$observation_period_end_date)

  expect_true(sum(grepl("og", omopgenerics::listSourceTables(cdm))) == 0)
  dropCreatedTables(cdm = cdm)
})

test_that("matchCohorts samples controls randomly and respects ratio per cluster", {
  skip_on_cran()

  cdm <- omopgenerics::cdmFromTables(
    tables = list(
      person = dplyr::tibble(
        person_id = 1:25L,
        gender_concept_id = 8532L,
        year_of_birth = 1980L,
        race_concept_id = 0L,
        ethnicity_concept_id = 0L
      ),
      observation_period = dplyr::tibble(
        observation_period_id = 1:25L,
        person_id = 1:25L,
        observation_period_start_date = as.Date("1990-01-01"),
        observation_period_end_date = as.Date("2025-01-01"),
        period_type_concept_id = 44814724L
      )
    ),
    cohortTables = list(
      cohort = dplyr::tibble(
        cohort_definition_id = 1L,
        subject_id = c(1L, 2L),
        cohort_start_date = as.Date(c("2005-01-01", "2010-01-01")),
        cohort_end_date = as.Date(c("2006-01-01", "2011-01-01"))
      )
    ),
    cdmName = "mock"
  ) |>
    copyCdm()

  # Ratio capping per cluster_id
  matched <- matchCohorts(cdm$cohort, name = "new_cohort", ratio = 2)
  controls <- matched |>
    dplyr::collect() |>
    dplyr::inner_join(settings(matched), by = "cohort_definition_id") |>
    dplyr::filter(.data$match_status == "control")
  perCluster <- controls |> dplyr::count(.data$cluster_id)
  expect_equal(nrow(perCluster), 2L)
  expect_true(all(perCluster$n == 2L))
  expect_false(any(controls$subject_id %in% c(1L, 2L)))

  # Repeated runs draw randomly rather than deterministically picking the same controls
  sampledSets <- vapply(
    1:5,
    function(i) {
      res <- matchCohorts(cdm$cohort, name = "new_cohort", ratio = 1)
      ids <- res |>
        dplyr::collect() |>
        dplyr::inner_join(settings(res), by = "cohort_definition_id") |>
        dplyr::filter(.data$match_status == "control") |>
        dplyr::pull("subject_id") |>
        sort()
      paste(ids, collapse = ",")
    },
    character(1)
  )
  expect_gt(dplyr::n_distinct(sampledSets), 1L)

  expect_true(sum(grepl("og", omopgenerics::listSourceTables(cdm))) == 0)
  dropCreatedTables(cdm = cdm)
})

test_that("keepOriginalCohorts works", {
  skip_on_cran()

  cdm <- omock::mockPerson(nPerson = 10) |>
    omock::mockObservationPeriod() |>
    omock::mockCohort(name = "cohort2", numberCohorts = 2) |>
    copyCdm()

  cohort <- cdm$cohort2 |> matchCohorts(cohortId = 1, keepOriginalCohorts = TRUE, name = "new_cohort")
  expect_identical(settings(cohort), dplyr::tibble(
    cohort_definition_id = as.integer(1:3),
    cohort_name = c("cohort_1", "cohort_1_sampled", "cohort_1_matched"),
    target_table_name = c(NA, rep("cohort2", 2)),
    target_cohort_id = c(NA, 1L, 1L),
    target_cohort_name = c(NA, "cohort_1_sampled", "cohort_1_sampled"),
    match_status = c(NA, "target", "control")
  ))
  expect_warning(cohort <- cdm$cohort2 |> matchCohorts(keepOriginalCohorts = TRUE))
  expect_identical(settings(cohort), dplyr::tibble(
    cohort_definition_id = as.integer(1:6),
    cohort_name = c("cohort_1", "cohort_2", "cohort_1_sampled", "cohort_2_sampled", "cohort_1_matched", "cohort_2_matched"),
    target_table_name = c(NA, NA, rep("cohort2", 4)),
    target_cohort_id = c(NA, NA, 1L, 2L, 1L, 2L),
    target_cohort_name = c(NA, NA, "cohort_1_sampled", "cohort_2_sampled", "cohort_1_sampled", "cohort_2_sampled"),
    match_status = c(NA, NA, "target", "target", "control", "control")
  ))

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

    expect_warning(cdm$my_cohort <- matchCohorts(cdm$my_cohort))

    expect_true(
      DBI::dbGetQuery(con, paste0("SELECT * FROM pg_indexes WHERE tablename = 'cc_my_cohort';")) |> dplyr::pull("indexdef") ==
        "CREATE INDEX cc_my_cohort_subject_id_cohort_start_date_idx ON public.cc_my_cohort USING btree (subject_id, cohort_start_date)"
    )

    expect_true(sum(grepl("og", omopgenerics::listSourceTables(cdm))) == 0)

    dropCreatedTables(cdm = cdm)
  }
})

test_that("matchCohorts with controlCohortTable and controlCohortId", {
  skip_on_cran()

  cdm <- omopgenerics::cdmFromTables(
    tables = list(
      person = dplyr::tibble(
        person_id = 1:10L,
        gender_concept_id = c(rep(8532L, 8), 8507L, 8532L),
        year_of_birth = c(rep(1980L, 9), 1990L),
        race_concept_id = 0L,
        ethnicity_concept_id = 0L
      ),
      observation_period = dplyr::tibble(
        observation_period_id = 1:10L,
        person_id = 1:10L,
        observation_period_start_date = as.Date("1990-01-01"),
        observation_period_end_date = as.Date("2025-01-01"),
        period_type_concept_id = 44814724L
      )
    ),
    cohortTables = list(
      cohort = dplyr::tibble(
        cohort_definition_id = c(1L, 2L),
        subject_id = c(1L, 2L),
        cohort_start_date = as.Date(c("2005-01-01", "2015-01-01")),
        cohort_end_date = as.Date(c("2006-01-01", "2016-01-01"))
      ),
      controls = dplyr::tibble(
        cohort_definition_id = c(1L, 1L, 1L, 1L, 1L, 1L, 1L, 2L, 2L, 2L),
        subject_id = c(1L, 3L, 4L, 4L, 5L, 9L, 10L, 6L, 7L, 2L),
        cohort_start_date = as.Date(c(
          "2000-01-01", "2000-01-01", "2000-01-01", "2004-01-01",
          "2006-01-01", "2000-01-01", "2000-01-01",
          "2000-01-01", "2012-01-01", "2010-01-01"
        )),
        cohort_end_date = as.Date(c(
          "2010-01-01", "2010-01-01", "2002-01-01", "2008-01-01",
          "2010-01-01", "2010-01-01", "2010-01-01",
          "2020-01-01", "2018-01-01", "2020-01-01"
        ))
      )
    ),
    cdmName = "mock"
  ) |>
    copyCdm()

  # Pairwise matching across all target and control cohorts
  matched <- matchCohorts(
    cohort = cdm$cohort,
    controlCohortTable = "controls",
    ratio = Inf,
    name = "matched_ctrl"
  )

  expect_identical(
    settings(matched),
    dplyr::tibble(
      cohort_definition_id = 1:8L,
      cohort_name = c(
        "cohort_1_cohort_1_sampled", "cohort_1_cohort_2_sampled",
        "cohort_2_cohort_1_sampled", "cohort_2_cohort_2_sampled",
        "cohort_1_cohort_1_matched", "cohort_1_cohort_2_matched",
        "cohort_2_cohort_1_matched", "cohort_2_cohort_2_matched"
      ),
      target_table_name = rep("cohort", 8),
      target_cohort_id = c(1L, 1L, 2L, 2L, 1L, 1L, 2L, 2L),
      target_cohort_name = rep(c(
        "cohort_1_cohort_1_sampled", "cohort_1_cohort_2_sampled",
        "cohort_2_cohort_1_sampled", "cohort_2_cohort_2_sampled"
      ), 2),
      control_table_name = rep("controls", 8),
      control_cohort_id = c(1L, 2L, 1L, 2L, 1L, 2L, 1L, 2L),
      control_cohort_name = rep(c("cohort_1", "cohort_2"), 4),
      match_status = c(rep("target", 4), rep("control", 4))
    )
  )

  records <- matched |>
    dplyr::collect() |>
    dplyr::inner_join(settings(matched), by = "cohort_definition_id")

  # Target 1 vs Control 1: excludes case (1), inactive (5), wrong sex (9), wrong yob (10), non-members (6,7,8)
  c11 <- records |> dplyr::filter(.data$cohort_name == "cohort_1_cohort_1_matched")
  expect_setequal(c11$subject_id, c(3L, 4L))
  expect_equal(c11$cohort_start_date, rep(as.Date("2005-01-01"), 2))
  expect_equal(
    c11 |> dplyr::arrange(.data$subject_id) |> dplyr::pull("cohort_end_date"),
    as.Date(c("2010-01-01", "2008-01-01"))
  )

  # Target 1 vs Control 2: only subject 6 is active on 2005-01-01
  c12 <- records |> dplyr::filter(.data$cohort_name == "cohort_1_cohort_2_matched")
  expect_equal(c12$subject_id, 6L)
  expect_equal(c12$cohort_start_date, as.Date("2005-01-01"))
  expect_equal(c12$cohort_end_date, as.Date("2020-01-01"))

  # Target 2 vs Control 1: no active controls on 2015-01-01 -> target and control both empty
  expect_equal(nrow(records |> dplyr::filter(.data$cohort_name == "cohort_2_cohort_1_sampled")), 0L)
  expect_equal(nrow(records |> dplyr::filter(.data$cohort_name == "cohort_2_cohort_1_matched")), 0L)

  # Target 2 vs Control 2: excludes case (2), keeps active controls 6 and 7
  c22 <- records |> dplyr::filter(.data$cohort_name == "cohort_2_cohort_2_matched")
  expect_setequal(c22$subject_id, c(6L, 7L))
  expect_equal(c22$cohort_start_date, rep(as.Date("2015-01-01"), 2))
  expect_equal(
    c22 |> dplyr::arrange(.data$subject_id) |> dplyr::pull("cohort_end_date"),
    as.Date(c("2020-01-01", "2018-01-01"))
  )

  # Subsetting with controlCohortId and ratio = 1
  matched_sub <- matchCohorts(
    cohort = cdm$cohort,
    cohortId = 1L,
    controlCohortTable = "controls",
    controlCohortId = 1L,
    ratio = 1,
    name = "matched_sub"
  )
  expect_equal(nrow(settings(matched_sub)), 2L)
  sub_controls <- matched_sub |>
    dplyr::collect() |>
    dplyr::inner_join(settings(matched_sub), by = "cohort_definition_id") |>
    dplyr::filter(.data$match_status == "control")
  expect_equal(nrow(sub_controls), 1L)
  expect_true(sub_controls$subject_id %in% c(3L, 4L))

  # Attrition references control cohort name
  att <- attrition(matched_sub)
  expect_true("First record per person in cohort_1" %in% att$reason)
  expect_true("Exclude individuals not in cohort_1" %in% att$reason)
  expect_true("Exclude individuals that do not have any match in cohort_1" %in% att$reason)
  expect_true("No possible pairs in cohort_1" %in% att$reason)

  # Tidyselect support for controlCohortId
  expect_no_error(
    matched_tidy <- matchCohorts(
      cohort = cdm$cohort,
      cohortId = 2L,
      controlCohortTable = "controls",
      controlCohortId = dplyr::ends_with("_2"),
      ratio = 1,
      name = "matched_tidy"
    )
  )
  expect_equal(settings(matched_tidy)$control_cohort_name, c("cohort_2", "cohort_2"))

  # Validation errors and warnings
  expect_error(
    matchCohorts(cdm$cohort, controlCohortTable = "not_in_cdm", name = "matched_err")
  )
  expect_error(
    matchCohorts(cdm$cohort, controlCohortTable = "controls", controlCohortId = 99L, name = "matched_err")
  )
  expect_warning(
    matchCohorts(cdm$cohort, controlCohortId = 1L, name = "matched_warn")
  )

  expect_true(sum(grepl("og", omopgenerics::listSourceTables(cdm))) == 0)
  dropCreatedTables(cdm = cdm)
})
