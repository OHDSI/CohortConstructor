test_that("simple stratification", {
  skip_on_cran()
  cdm <- omopgenerics::cdmFromTables(
    tables = list(
      "person" = dplyr::tibble(
        "person_id" = 1:4L,
        "gender_concept_id" = 0L,
        "year_of_birth" = 0L,
        "month_of_birth" = 0L,
        "day_of_birth" = 0L,
        "race_concept_id" = 0L,
        "ethnicity_concept_id" = 0L
      ),
      "observation_period" = dplyr::tibble(
        "observation_period_id" = 1:4L,
        "person_id" = 1:4L,
        "observation_period_start_date" = as.Date("2000-01-01"),
        "observation_period_end_date" = as.Date("2024-01-01"),
        "period_type_concept_id" = 0L
      )
    ),
    cdmName = "mock db",
    cohortTables = list(
      "cohort1" = dplyr::tibble(
        "cohort_definition_id" = as.integer(c(1, 1, 1, 2, 2, 3)),
        "subject_id" = as.integer(c(1, 2, 1, 3, 4, 1)),
        "cohort_start_date" = as.Date(c(
          "2020-01-01", "2020-01-02", "2020-01-03", "2020-01-04", "2020-01-05",
          "2020-01-06"
        )),
        "cohort_end_date" = as.Date(c(
          "2020-01-01", "2020-01-02", "2020-01-03", "2020-01-04", "2020-01-05",
          "2020-01-06"
        )),
        "extra_column" = c(1, 2, 3, 4, 5, 6),
        "blood_type" = c("A", "B", "A", "A", "B", "0"),
        "sex" = c("Female", "Female", "Female", "Male", "Female", "Male"),
        "age_group" = c("child", "adult", "adult", "child", "child", "child")
      )
    )
  ) |>
    copyCdm()

  expect_warning(cdm$cohort1 <- stratifyCohorts(cdm$cohort1, strata = list()))
  expect_no_error(
    cdm$new_cohort <- stratifyCohorts(cdm$cohort1, name = "new_cohort", strata = list())
  )
  expect_no_error(
    cdm$new_cohort <- cdm$cohort1 |>
      stratifyCohorts(
        strata = list(c("blood_type", "age_group"), "sex"),
        name = "new_cohort"
      )
  )
  # 3 cdi * 3 blood * 2 age + 3 cdi * 2 sex
  expect_true(cdm$new_cohort |> settings() |> nrow() == 24)
  expect_true(
    all(colnames(cdm$new_cohort) %in% c(
      'cohort_definition_id', 'subject_id', 'cohort_start_date', 'cohort_end_date', 'extra_column',
      'blood_type', 'sex', 'age_group'
      ))
  )
  cdi <- settings(cdm$new_cohort) |>
    dplyr::filter(.data$blood_type == "A" & .data$age_group == "adult")
  expect_true(nrow(cdi) == 3)
  attritionCdi <- attrition(cdm$new_cohort) |>
    dplyr::filter(.data$cohort_definition_id %in% .env$cdi$cohort_definition_id) |>
    dplyr::arrange(.data$cohort_definition_id, .data$reason_id)
  expect_true(nrow(attritionCdi) == 9)
  expect_identical(
    attritionCdi$reason |> unique() |> tolower() |> sort(), c(
      "filter strata: age_group == adult", "filter strata: blood_type == a",
      "initial qualifying events"
    )
  )
  expect_true(all(attritionCdi$number_records == c(3, 2, 1, 2, 1, 0, 1, 0, 0)))
  expect_true(all(attritionCdi$number_subjects == c(2, 2, 1, 2, 1, 0, 1, 0, 0)))
  expect_true(all(attritionCdi$excluded_records == c(0, 1, 1, 0, 1, 1, 0, 1, 0)))
  expect_true(all(attritionCdi$excluded_subjects == c(0, 0, 1, 0, 1, 1, 0, 1, 0)))

  expect_no_error(
    cdm$new_cohort_1 <- cdm$cohort1 |>
      stratifyCohorts(
        cohortId = "cohort_1",
        strata = list(c("blood_type", "age_group"), "sex"),
        name = "new_cohort_1"
      )
  )
  # 3 cdi * 3 blood * 2 age + 3 cdi * 2 sex
  expect_true(cdm$new_cohort_1 |> settings() |> nrow() == 8)

  cdi <- settings(cdm$new_cohort_1) |>
    dplyr::filter(.data$blood_type == "A" & .data$age_group == "adult")
  expect_true(nrow(cdi) == 1)

  attritionCdi <- attrition(cdm$new_cohort_1) |>
    dplyr::filter(.data$cohort_definition_id %in% .env$cdi$cohort_definition_id) |>
    dplyr::arrange(.data$cohort_definition_id, .data$reason_id)
  expect_true(nrow(attritionCdi) == 3)
  expect_identical(
    attritionCdi$reason |> unique() |> tolower() |> sort(), c(
      "filter strata: age_group == adult", "filter strata: blood_type == a",
      "initial qualifying events"
    )
  )
  expect_true(all(attritionCdi$number_records == c(3, 2, 1)))
  expect_true(all(attritionCdi$number_subjects == c(2, 2, 1)))
  expect_true(all(attritionCdi$excluded_records == c(0, 1, 1)))
  expect_true(all(attritionCdi$excluded_subjects == c(0, 0, 1)))
  expect_identical(colnames(cdm$new_cohort_1), c('cohort_definition_id', 'subject_id', 'cohort_start_date', 'cohort_end_date',
                                                 'extra_column', 'blood_type', 'sex', 'age_group'))

  # test settings drop columns
  expect_message(
    cdm$new_cohort2 <- cdm$new_cohort_1 |>
      stratifyCohorts(
        strata = list(c("blood_type", "age_group"), "sex"),
        name = "new_cohort2"
      )
  )
  expect_identical(colnames(cdm$new_cohort2),
                   c('cohort_definition_id', 'subject_id', 'cohort_start_date', 'cohort_end_date', 'extra_column',
                     'blood_type', 'sex', 'age_group'))

  cdm$new_cohort3 <- cdm$new_cohort |>
    stratifyCohorts(
      cohortId = dplyr::ends_with("1_a_adult"),
      strata = list(),
      name = "new_cohort3"
    )
  expect_identical(collectCohort(cdm$new_cohort2, 1), collectCohort(cdm$new_cohort3, 1))

  # empty cohort
  cdm <- omopgenerics::emptyCohortTable(cdm, "empty_cohort")
  cdm$empty_cohort <- cdm$empty_cohort |> PatientProfiles::addSex(name = "empty_cohort")
  expect_warning(expect_warning(cdm$empty_cohort <- stratifyCohorts(cdm$empty_cohort, strata = list("sex"))))
  expect_true(cdm$empty_cohort |> dplyr::tally() |> dplyr::pull("n") == 0)

  # extra columns in settings and strata
  attr(cdm$cohort1, "cohort_set") <- attr(cdm$cohort1, "cohort_set") |> dplyr::mutate(sex = NA)
  expect_message(cdm$extracols <- stratifyCohorts(cdm$cohort1, strata = list("sex"), name = "extracols"))
  expect_true(all(settings(cdm$extracols)$sex |> unique() == c("Female", "Male")))

  # no column in the cohort
  expect_error(cdm$new_cohort <- stratifyCohorts(cdm$cohort1, strata = list("not_a_column"), name = "hi"))

  expect_true(sum(grepl("og", omopgenerics::listSourceTables(cdm))) == 0)

  # test indexes
  if (dbToTest == "postgres CDMConnector") {
    expect_true(
      DBI::dbGetQuery(CDMConnector::cdmCon(cdm), paste0("SELECT * FROM pg_indexes WHERE tablename = 'coco_test_new_cohort';")) |> dplyr::pull("indexdef") ==
        "CREATE INDEX coco_test_new_cohort_subject_id_cohort_start_date_idx ON public.coco_test_new_cohort USING btree (subject_id, cohort_start_date)"
    )
  }

  dropCreatedTables(cdm = cdm)
})

test_that("stratifyBySex", {
  skip_on_cran()
  cdm <- omopgenerics::cdmFromTables(
    tables = list(
      "person" = dplyr::tibble(
        "person_id" = 1:6L,
        "gender_concept_id" = as.integer(c(8532, 8507, 0, 8532, 8507, 8551)),
        "year_of_birth" = 0L,
        "month_of_birth" = 0L,
        "day_of_birth" = 0L,
        "race_concept_id" = 0L,
        "ethnicity_concept_id" = 0L
      ),
      "observation_period" = dplyr::tibble(
        "observation_period_id" = 1:6L,
        "person_id" = 1:6L,
        "observation_period_start_date" = as.Date("2000-01-01"),
        "observation_period_end_date" = as.Date("2024-01-01"),
        "period_type_concept_id" = 0L
      )
    ),
    cdmName = "mock db",
    cohortTables = list(
      "cohort1" = dplyr::tibble(
        "cohort_definition_id" = as.integer(c(1, 1, 1, 1, 2, 2, 3, 4)),
        "subject_id" = as.integer(c(1, 1, 2, 3, 4, 3, 5, 6)),
        "cohort_start_date" = as.Date(c(
          "2020-01-01", "2020-01-03", "2020-01-02", "2020-01-04",
          "2020-01-05", "2020-01-06", "2020-01-07", "2020-01-08"
        )),
        "cohort_end_date" = as.Date(c(
          "2020-01-01", "2020-01-03", "2020-01-02", "2020-01-04",
          "2020-01-05", "2020-01-06", "2020-01-07", "2020-01-08"
        )),
        "extra_column" = c(1, 2, 3, 4, 5, 6, 7, 8)
      ),
      "cohort_with_sex" = dplyr::tibble(
        "cohort_definition_id" = as.integer(c(1, 1)),
        "subject_id" = as.integer(c(1, 2)),
        "cohort_start_date" = as.Date(c("2020-01-01", "2020-01-02")),
        "cohort_end_date" = as.Date(c("2020-01-01", "2020-01-02")),
        "extra_column" = c(10, 20),
        "sex" = c("orig_1", "orig_2")
      )
    )
  ) |>
    copyCdm()

  # mixed, single-sex, and all-missing cohorts together
  expect_no_error(
    cdm$cohort_sex <- stratifyBySex(cdm$cohort1, name = "cohort_sex")
  )
  # 4 cohorts * 2 sexes (Female and Male)
  expect_true(cdm$cohort_sex |> settings() |> nrow() == 8)
  expect_identical(
    colnames(cdm$cohort_sex),
    c("cohort_definition_id", "subject_id", "cohort_start_date", "cohort_end_date", "extra_column")
  )
  expect_identical(
    unique(settings(cdm$cohort_sex)$target_cohort_table_name),
    "cohort1"
  )
  expect_identical(
    sort(settings(cdm$cohort_sex)$cohort_name),
    sort(c(
      "cohort_1_female", "cohort_1_male",
      "cohort_2_female", "cohort_2_male",
      "cohort_3_female", "cohort_3_male",
      "cohort_4_female", "cohort_4_male"
    ))
  )

  # cohort_1 (2 Female records / 1 subject, 1 Male, 1 missing)
  id_1f <- settings(cdm$cohort_sex) |>
    dplyr::filter(.data$cohort_name == "cohort_1_female") |>
    dplyr::pull("cohort_definition_id")
  id_1m <- settings(cdm$cohort_sex) |>
    dplyr::filter(.data$cohort_name == "cohort_1_male") |>
    dplyr::pull("cohort_definition_id")

  expect_identical(
    cdm$cohort_sex |>
      dplyr::filter(.data$cohort_definition_id == .env$id_1f) |>
      dplyr::collect() |>
      dplyr::arrange(.data$cohort_start_date) |>
      dplyr::pull("extra_column"),
    c(1, 2)
  )
  expect_identical(
    cdm$cohort_sex |>
      dplyr::filter(.data$cohort_definition_id == .env$id_1m) |>
      dplyr::pull("extra_column"),
    3
  )

  att_1f <- attrition(cdm$cohort_sex) |>
    dplyr::filter(.data$cohort_definition_id == .env$id_1f) |>
    dplyr::arrange(.data$reason_id)
  expect_identical(
    att_1f$reason,
    c("Initial qualifying events", "Not female")
  )
  expect_true(all(att_1f$number_records == c(4, 2)))
  expect_true(all(att_1f$number_subjects == c(3, 1)))
  expect_true(all(att_1f$excluded_records == c(0, 2)))
  expect_true(all(att_1f$excluded_subjects == c(0, 2)))

  att_1m <- attrition(cdm$cohort_sex) |>
    dplyr::filter(.data$cohort_definition_id == .env$id_1m) |>
    dplyr::arrange(.data$reason_id)
  expect_identical(
    att_1m$reason,
    c("Initial qualifying events", "Not male")
  )
  expect_true(all(att_1m$number_records == c(4, 1)))
  expect_true(all(att_1m$number_subjects == c(3, 1)))
  expect_true(all(att_1m$excluded_records == c(0, 3)))
  expect_true(all(att_1m$excluded_subjects == c(0, 2)))

  # female + missing only -> returns empty male cohort
  expect_no_error(
    cdm$female_only <- stratifyBySex(cdm$cohort1, cohortId = "cohort_2", name = "female_only")
  )
  expect_true(cdm$female_only |> settings() |> nrow() == 2)
  expect_identical(
    sort(settings(cdm$female_only)$cohort_name),
    c("cohort_2_female", "cohort_2_male")
  )
  id_2f <- settings(cdm$female_only) |>
    dplyr::filter(.data$cohort_name == "cohort_2_female") |>
    dplyr::pull("cohort_definition_id")
  id_2m <- settings(cdm$female_only) |>
    dplyr::filter(.data$cohort_name == "cohort_2_male") |>
    dplyr::pull("cohort_definition_id")
  expect_true(collectCohort(cdm$female_only, id_2f) |> nrow() == 1)
  expect_true(collectCohort(cdm$female_only, id_2m) |> nrow() == 0)

  att_2m <- attrition(cdm$female_only) |>
    dplyr::filter(.data$cohort_definition_id == .env$id_2m) |>
    dplyr::arrange(.data$reason_id)
  expect_identical(
    att_2m$reason,
    c("Initial qualifying events", "Not male")
  )
  expect_true(all(att_2m$number_records == c(2, 0)))
  expect_true(all(att_2m$number_subjects == c(2, 0)))
  expect_true(all(att_2m$excluded_records == c(0, 2)))
  expect_true(all(att_2m$excluded_subjects == c(0, 2)))

  # male only -> returns empty female cohort
  expect_no_error(
    cdm$male_only <- stratifyBySex(cdm$cohort1, cohortId = 3, name = "male_only")
  )
  expect_true(cdm$male_only |> settings() |> nrow() == 2)
  expect_identical(
    sort(settings(cdm$male_only)$cohort_name),
    c("cohort_3_female", "cohort_3_male")
  )
  id_3f <- settings(cdm$male_only) |>
    dplyr::filter(.data$cohort_name == "cohort_3_female") |>
    dplyr::pull("cohort_definition_id")
  id_3m <- settings(cdm$male_only) |>
    dplyr::filter(.data$cohort_name == "cohort_3_male") |>
    dplyr::pull("cohort_definition_id")
  expect_true(collectCohort(cdm$male_only, id_3f) |> nrow() == 0)
  expect_true(collectCohort(cdm$male_only, id_3m) |> nrow() == 1)

  att_3f <- attrition(cdm$male_only) |>
    dplyr::filter(.data$cohort_definition_id == .env$id_3f) |>
    dplyr::arrange(.data$reason_id)
  expect_identical(
    att_3f$reason,
    c("Initial qualifying events", "Not female")
  )
  expect_true(all(att_3f$number_records == c(1, 0)))
  expect_true(all(att_3f$number_subjects == c(1, 0)))
  expect_true(all(att_3f$excluded_records == c(0, 1)))
  expect_true(all(att_3f$excluded_subjects == c(0, 1)))

  # all missing/unknown sex (nRecords == 0 branch) -> returns empty female & male cohorts
  expect_no_error(
    cdm$missing_only <- stratifyBySex(cdm$cohort1, cohortId = 4, name = "missing_only")
  )
  expect_true(cdm$missing_only |> settings() |> nrow() == 2)
  expect_identical(
    sort(settings(cdm$missing_only)$cohort_name),
    c("cohort_4_female", "cohort_4_male")
  )
  expect_identical(
    colnames(cdm$missing_only),
    c("cohort_definition_id", "subject_id", "cohort_start_date", "cohort_end_date", "extra_column")
  )
  expect_true(cdm$missing_only |> dplyr::tally() |> dplyr::pull("n") == 0)

  att_4 <- attrition(cdm$missing_only) |>
    dplyr::arrange(.data$cohort_definition_id, .data$reason_id)
  expect_identical(
    att_4$reason,
    c("Initial qualifying events", "Not female", "Initial qualifying events", "Not male")
  )
  expect_true(all(att_4$number_records == c(1, 0, 1, 0)))
  expect_true(all(att_4$number_subjects == c(1, 0, 1, 0)))
  expect_true(all(att_4$excluded_records == c(0, 1, 0, 1)))
  expect_true(all(att_4$excluded_subjects == c(0, 1, 0, 1)))

  # pre-existing sex column in cohort table is preserved while metadata uses "sex"
  expect_no_error(
    cdm$cohort_with_sex_out <- stratifyBySex(cdm$cohort_with_sex, name = "cohort_with_sex_out")
  )
  expect_identical(
    colnames(cdm$cohort_with_sex_out),
    c("cohort_definition_id", "subject_id", "cohort_start_date", "cohort_end_date", "extra_column", "sex")
  )
  id_ws_f <- settings(cdm$cohort_with_sex_out) |>
    dplyr::filter(.data$cohort_name == "cohort_1_female") |>
    dplyr::pull("cohort_definition_id")
  expect_identical(
    cdm$cohort_with_sex_out |>
      dplyr::filter(.data$cohort_definition_id == .env$id_ws_f) |>
      dplyr::pull("sex"),
    "orig_1"
  )
  expect_identical(unique(settings(cdm$cohort_with_sex_out)$strata_columns), "sex")
  expect_true(all(
    c("Not female", "Not male") %in%
      attrition(cdm$cohort_with_sex_out)$reason
  ))

  # pre-existing sex column in settings is overwritten with message
  attr(cdm$cohort1, "cohort_set") <- attr(cdm$cohort1, "cohort_set") |>
    dplyr::mutate("sex" = NA_character_)
  expect_message(
    cdm$cohort_sex_meta <- stratifyBySex(cdm$cohort1, cohortId = 1, name = "cohort_sex_meta")
  )
  expect_identical(sort(unique(settings(cdm$cohort_sex_meta)$sex)), c("Female", "Male"))

  # invalid cohortId and empty cohort table
  expect_warning(expect_warning(
    cdm$invalid_sex <- stratifyBySex(cdm$cohort1, cohortId = 99L, name = "invalid_sex")
  ))
  expect_true(cdm$invalid_sex |> dplyr::tally() |> dplyr::pull("n") == 0)

  cdm <- omopgenerics::emptyCohortTable(cdm, "empty_cohort")
  expect_warning(expect_warning(
    cdm$empty_cohort <- stratifyBySex(cdm$empty_cohort)
  ))
  expect_true(cdm$empty_cohort |> dplyr::tally() |> dplyr::pull("n") == 0)

  # overwrite input cohort when name is omitted
  expect_message(expect_warning(
    cdm$cohort1 <- stratifyBySex(cdm$cohort1)
  ))
  expect_true(cdm$cohort1 |> settings() |> nrow() == 8)

  # no lingering intermediate tables
  expect_true(sum(grepl("og", omopgenerics::listSourceTables(cdm))) == 0)

  # test indexes
  if (dbToTest == "postgres CDMConnector") {
    expect_true(
      DBI::dbGetQuery(
        CDMConnector::cdmCon(cdm),
        "SELECT * FROM pg_indexes WHERE tablename = 'coco_test_cohort_sex';"
      ) |>
        dplyr::pull("indexdef") ==
        "CREATE INDEX coco_test_cohort_sex_subject_id_cohort_start_date_idx ON public.coco_test_cohort_sex USING btree (subject_id, cohort_start_date)"
    )
  }

  dropCreatedTables(cdm = cdm)
})

test_that("stratifyByAgeGroup", {
  skip_on_cran()
  cdm <- omopgenerics::cdmFromTables(
    tables = list(
      "person" = dplyr::tibble(
        "person_id" = 1:6L,
        "gender_concept_id" = 8532L,
        "year_of_birth" = as.integer(c(2010, 1990, 1940, 2005, 1980, 1930)),
        "month_of_birth" = 1L,
        "day_of_birth" = 1L,
        "race_concept_id" = 0L,
        "ethnicity_concept_id" = 0L
      ),
      "observation_period" = dplyr::tibble(
        "observation_period_id" = 1:6L,
        "person_id" = 1:6L,
        "observation_period_start_date" = as.Date("2000-01-01"),
        "observation_period_end_date" = as.Date("2024-01-01"),
        "period_type_concept_id" = 0L
      )
    ),
    cdmName = "mock db",
    cohortTables = list(
      "cohort1" = dplyr::tibble(
        "cohort_definition_id" = as.integer(c(1, 1, 1, 1, 2, 2, 3, 4)),
        "subject_id" = as.integer(c(1, 1, 2, 3, 4, 3, 5, 6)),
        "cohort_start_date" = as.Date(c(
          "2020-01-01", "2020-01-03", "2020-01-02", "2020-01-04",
          "2020-01-05", "2020-01-06", "2020-01-07", "2020-01-08"
        )),
        "cohort_end_date" = as.Date(c(
          "2020-01-01", "2020-01-03", "2020-01-02", "2020-01-04",
          "2020-01-05", "2020-01-06", "2020-01-07", "2020-01-08"
        )),
        "extra_column" = c(1, 2, 3, 4, 5, 6, 7, 8)
      ),
      "cohort_with_age" = dplyr::tibble(
        "cohort_definition_id" = as.integer(c(1, 1)),
        "subject_id" = as.integer(c(1, 2)),
        "cohort_start_date" = as.Date(c("2020-01-01", "2020-01-02")),
        "cohort_end_date" = as.Date(c("2020-01-01", "2020-01-02")),
        "extra_column" = c(10, 20),
        "age" = c(999, 888),
        "age_group" = c("orig_1", "orig_2")
      ),
      "cohort_multi_entry" = dplyr::tibble(
        "cohort_definition_id" = as.integer(c(1, 1, 2)),
        "subject_id" = as.integer(c(4, 4, 4)),
        "cohort_start_date" = as.Date(c("2020-01-01", "2023-06-01", "2023-06-01")),
        "cohort_end_date" = as.Date(c("2020-01-01", "2023-06-01", "2023-06-01")),
        "extra_column" = c(101, 102, 201)
      )
    )
  ) |>
    copyCdm()

  ageGroups <- list(c(0, 17), c(18, 64))

  # mixed, single-group, and all-None cohorts together
  expect_no_error(
    cdm$cohort_age <- stratifyByAgeGroup(
      cdm$cohort1,
      ageGroup = ageGroups,
      name = "cohort_age"
    )
  )
  # 4 cohorts * 2 age groups
  expect_true(cdm$cohort_age |> settings() |> nrow() == 8)
  expect_identical(
    colnames(cdm$cohort_age),
    c("cohort_definition_id", "subject_id", "cohort_start_date", "cohort_end_date", "extra_column")
  )
  expect_identical(
    unique(settings(cdm$cohort_age)$target_cohort_table_name),
    "cohort1"
  )
  expect_identical(
    sort(settings(cdm$cohort_age)$cohort_name),
    sort(c(
      "cohort_1_0_to_17", "cohort_1_18_to_64",
      "cohort_2_0_to_17", "cohort_2_18_to_64",
      "cohort_3_0_to_17", "cohort_3_18_to_64",
      "cohort_4_0_to_17", "cohort_4_18_to_64"
    ))
  )

  # cohort_1 (2 records / 1 subject in 0 to 17, 1 in 18 to 64, 1 outside bands)
  id_1a <- settings(cdm$cohort_age) |>
    dplyr::filter(.data$cohort_name == "cohort_1_0_to_17") |>
    dplyr::pull("cohort_definition_id")
  id_1b <- settings(cdm$cohort_age) |>
    dplyr::filter(.data$cohort_name == "cohort_1_18_to_64") |>
    dplyr::pull("cohort_definition_id")

  expect_identical(
    cdm$cohort_age |>
      dplyr::filter(.data$cohort_definition_id == .env$id_1a) |>
      dplyr::collect() |>
      dplyr::arrange(.data$cohort_start_date) |>
      dplyr::pull("extra_column"),
    c(1, 2)
  )
  expect_identical(
    cdm$cohort_age |>
      dplyr::filter(.data$cohort_definition_id == .env$id_1b) |>
      dplyr::pull("extra_column"),
    3
  )

  att_1a <- attrition(cdm$cohort_age) |>
    dplyr::filter(.data$cohort_definition_id == .env$id_1a) |>
    dplyr::arrange(.data$reason_id)
  expect_identical(
    att_1a$reason,
    c("Initial qualifying events", "Not in age group 0 to 17")
  )
  expect_true(all(att_1a$number_records == c(4, 2)))
  expect_true(all(att_1a$number_subjects == c(3, 1)))
  expect_true(all(att_1a$excluded_records == c(0, 2)))
  expect_true(all(att_1a$excluded_subjects == c(0, 2)))

  att_1b <- attrition(cdm$cohort_age) |>
    dplyr::filter(.data$cohort_definition_id == .env$id_1b) |>
    dplyr::arrange(.data$reason_id)
  expect_identical(
    att_1b$reason,
    c("Initial qualifying events", "Not in age group 18 to 64")
  )
  expect_true(all(att_1b$number_records == c(4, 1)))
  expect_true(all(att_1b$number_subjects == c(3, 1)))
  expect_true(all(att_1b$excluded_records == c(0, 3)))
  expect_true(all(att_1b$excluded_subjects == c(0, 2)))

  # 0 to 17 + None only -> returns empty 18 to 64 cohort
  expect_no_error(
    cdm$young_only <- stratifyByAgeGroup(
      cdm$cohort1,
      ageGroup = ageGroups,
      cohortId = "cohort_2",
      name = "young_only"
    )
  )
  expect_true(cdm$young_only |> settings() |> nrow() == 2)
  expect_identical(
    sort(settings(cdm$young_only)$cohort_name),
    c("cohort_2_0_to_17", "cohort_2_18_to_64")
  )
  id_2a <- settings(cdm$young_only) |>
    dplyr::filter(.data$cohort_name == "cohort_2_0_to_17") |>
    dplyr::pull("cohort_definition_id")
  id_2b <- settings(cdm$young_only) |>
    dplyr::filter(.data$cohort_name == "cohort_2_18_to_64") |>
    dplyr::pull("cohort_definition_id")
  expect_true(collectCohort(cdm$young_only, id_2a) |> nrow() == 1)
  expect_true(collectCohort(cdm$young_only, id_2b) |> nrow() == 0)

  att_2b <- attrition(cdm$young_only) |>
    dplyr::filter(.data$cohort_definition_id == .env$id_2b) |>
    dplyr::arrange(.data$reason_id)
  expect_identical(
    att_2b$reason,
    c("Initial qualifying events", "Not in age group 18 to 64")
  )
  expect_true(all(att_2b$number_records == c(2, 0)))
  expect_true(all(att_2b$number_subjects == c(2, 0)))
  expect_true(all(att_2b$excluded_records == c(0, 2)))
  expect_true(all(att_2b$excluded_subjects == c(0, 2)))

  # 18 to 64 only -> returns empty 0 to 17 cohort
  expect_no_error(
    cdm$adult_only <- stratifyByAgeGroup(
      cdm$cohort1,
      ageGroup = ageGroups,
      cohortId = 3,
      name = "adult_only"
    )
  )
  expect_true(cdm$adult_only |> settings() |> nrow() == 2)
  expect_identical(
    sort(settings(cdm$adult_only)$cohort_name),
    c("cohort_3_0_to_17", "cohort_3_18_to_64")
  )
  id_3a <- settings(cdm$adult_only) |>
    dplyr::filter(.data$cohort_name == "cohort_3_0_to_17") |>
    dplyr::pull("cohort_definition_id")
  id_3b <- settings(cdm$adult_only) |>
    dplyr::filter(.data$cohort_name == "cohort_3_18_to_64") |>
    dplyr::pull("cohort_definition_id")
  expect_true(collectCohort(cdm$adult_only, id_3a) |> nrow() == 0)
  expect_true(collectCohort(cdm$adult_only, id_3b) |> nrow() == 1)

  att_3a <- attrition(cdm$adult_only) |>
    dplyr::filter(.data$cohort_definition_id == .env$id_3a) |>
    dplyr::arrange(.data$reason_id)
  expect_identical(
    att_3a$reason,
    c("Initial qualifying events", "Not in age group 0 to 17")
  )
  expect_true(all(att_3a$number_records == c(1, 0)))
  expect_true(all(att_3a$number_subjects == c(1, 0)))
  expect_true(all(att_3a$excluded_records == c(0, 1)))
  expect_true(all(att_3a$excluded_subjects == c(0, 1)))

  # all outside age groups (nRecords == 0 branch) -> returns empty cohorts for all bands
  expect_no_error(
    cdm$none_only <- stratifyByAgeGroup(
      cdm$cohort1,
      ageGroup = ageGroups,
      cohortId = 4,
      name = "none_only"
    )
  )
  expect_true(cdm$none_only |> settings() |> nrow() == 2)
  expect_identical(
    sort(settings(cdm$none_only)$cohort_name),
    c("cohort_4_0_to_17", "cohort_4_18_to_64")
  )
  expect_identical(
    colnames(cdm$none_only),
    c("cohort_definition_id", "subject_id", "cohort_start_date", "cohort_end_date", "extra_column")
  )
  expect_true(cdm$none_only |> dplyr::tally() |> dplyr::pull("n") == 0)

  att_4 <- attrition(cdm$none_only) |>
    dplyr::arrange(.data$cohort_definition_id, .data$reason_id)
  expect_identical(
    att_4$reason,
    c(
      "Initial qualifying events", "Not in age group 0 to 17",
      "Initial qualifying events", "Not in age group 18 to 64"
    )
  )
  expect_true(all(att_4$number_records == c(1, 0, 1, 0)))
  expect_true(all(att_4$number_subjects == c(1, 0, 1, 0)))
  expect_true(all(att_4$excluded_records == c(0, 1, 0, 1)))
  expect_true(all(att_4$excluded_subjects == c(0, 1, 0, 1)))

  # named age groups in snake_case + empty band
  expect_no_error(
    cdm$named_age <- stratifyByAgeGroup(
      cdm$cohort1,
      ageGroup = list(
        "child" = c(0, 17),
        "young_adult" = c(18, 64),
        "centenarian" = c(100, Inf)
      ),
      cohortId = 1,
      name = "named_age"
    )
  )
  expect_identical(
    sort(settings(cdm$named_age)$cohort_name),
    c("cohort_1_centenarian", "cohort_1_child", "cohort_1_young_adult")
  )
  expect_true(all(
    c(
      "Not in age group child",
      "Not in age group young_adult",
      "Not in age group centenarian"
    ) %in% attrition(cdm$named_age)$reason
  ))
  id_cent <- settings(cdm$named_age) |>
    dplyr::filter(.data$cohort_name == "cohort_1_centenarian") |>
    dplyr::pull("cohort_definition_id")
  expect_true(collectCohort(cdm$named_age, id_cent) |> nrow() == 0)

  # non-snake_case user-supplied names error
  expect_error(
    stratifyByAgeGroup(
      cdm$cohort1,
      ageGroup = list("child" = c(0, 17), "young adult" = c(18, 64)),
      cohortId = 1,
      name = "bad_name_space"
    )
  )
  expect_error(
    stratifyByAgeGroup(
      cdm$cohort1,
      ageGroup = list("Child" = c(0, 17), "Adult" = c(18, 64)),
      cohortId = 1,
      name = "bad_name_case"
    )
  )

  # pre-existing age & age_group columns are preserved while metadata uses "age_group"
  expect_no_error(
    cdm$cohort_with_age_out <- stratifyByAgeGroup(
      cdm$cohort_with_age,
      ageGroup = ageGroups,
      name = "cohort_with_age_out"
    )
  )
  expect_identical(
    colnames(cdm$cohort_with_age_out),
    c(
      "cohort_definition_id", "subject_id", "cohort_start_date",
      "cohort_end_date", "extra_column", "age", "age_group"
    )
  )
  id_wa <- settings(cdm$cohort_with_age_out) |>
    dplyr::filter(.data$cohort_name == "cohort_1_0_to_17") |>
    dplyr::pull("cohort_definition_id")
  res_wa <- cdm$cohort_with_age_out |>
    dplyr::filter(.data$cohort_definition_id == .env$id_wa) |>
    dplyr::collect()
  expect_identical(res_wa$age, 999)
  expect_identical(res_wa$age_group, "orig_1")
  expect_identical(unique(settings(cdm$cohort_with_age_out)$strata_columns), "age_group")
  expect_true(all(
    c("Not in age group 0 to 17", "Not in age group 18 to 64") %in%
      attrition(cdm$cohort_with_age_out)$reason
  ))

  # pre-existing age_group column in settings is overwritten with message
  attr(cdm$cohort1, "cohort_set") <- attr(cdm$cohort1, "cohort_set") |>
    dplyr::mutate("age_group" = NA_character_)
  expect_message(
    cdm$cohort_age_meta <- stratifyByAgeGroup(
      cdm$cohort1,
      ageGroup = ageGroups,
      cohortId = 1,
      name = "cohort_age_meta"
    )
  )
  expect_identical(
    sort(unique(settings(cdm$cohort_age_meta)$age_group)),
    c("0 to 17", "18 to 64")
  )

  # subject ageing across bands: atFirst = FALSE vs TRUE
  expect_no_error(
    cdm$multi_each <- stratifyByAgeGroup(
      cdm$cohort_multi_entry,
      ageGroup = ageGroups,
      atFirst = FALSE,
      name = "multi_each"
    )
  )
  id_me_1a <- settings(cdm$multi_each) |>
    dplyr::filter(.data$cohort_name == "cohort_1_0_to_17") |>
    dplyr::pull("cohort_definition_id")
  id_me_1b <- settings(cdm$multi_each) |>
    dplyr::filter(.data$cohort_name == "cohort_1_18_to_64") |>
    dplyr::pull("cohort_definition_id")

  # each entry is assigned to its own age band; subject appears in both
  expect_identical(
    cdm$multi_each |>
      dplyr::filter(.data$cohort_definition_id == .env$id_me_1a) |>
      dplyr::pull("extra_column"),
    101
  )
  expect_identical(
    cdm$multi_each |>
      dplyr::filter(.data$cohort_definition_id == .env$id_me_1b) |>
      dplyr::pull("extra_column"),
    102
  )

  att_me_1a <- attrition(cdm$multi_each) |>
    dplyr::filter(.data$cohort_definition_id == .env$id_me_1a) |>
    dplyr::arrange(.data$reason_id)
  expect_true(all(att_me_1a$number_records == c(2, 1)))
  expect_true(all(att_me_1a$number_subjects == c(1, 1)))
  expect_true(all(att_me_1a$excluded_records == c(0, 1)))
  expect_true(all(att_me_1a$excluded_subjects == c(0, 0)))

  att_me_1b <- attrition(cdm$multi_each) |>
    dplyr::filter(.data$cohort_definition_id == .env$id_me_1b) |>
    dplyr::arrange(.data$reason_id)
  expect_true(all(att_me_1b$number_records == c(2, 1)))
  expect_true(all(att_me_1b$number_subjects == c(1, 1)))
  expect_true(all(att_me_1b$excluded_records == c(0, 1)))
  expect_true(all(att_me_1b$excluded_subjects == c(0, 0)))

  expect_no_error(
    cdm$multi_first <- stratifyByAgeGroup(
      cdm$cohort_multi_entry,
      ageGroup = ageGroups,
      atFirst = TRUE,
      name = "multi_first"
    )
  )
  expect_identical(
    colnames(cdm$multi_first),
    c("cohort_definition_id", "subject_id", "cohort_start_date", "cohort_end_date", "extra_column")
  )

  id_mf_1a <- settings(cdm$multi_first) |>
    dplyr::filter(.data$cohort_name == "cohort_1_0_to_17") |>
    dplyr::pull("cohort_definition_id")
  id_mf_1b <- settings(cdm$multi_first) |>
    dplyr::filter(.data$cohort_name == "cohort_1_18_to_64") |>
    dplyr::pull("cohort_definition_id")
  id_mf_2a <- settings(cdm$multi_first) |>
    dplyr::filter(.data$cohort_name == "cohort_2_0_to_17") |>
    dplyr::pull("cohort_definition_id")
  id_mf_2b <- settings(cdm$multi_first) |>
    dplyr::filter(.data$cohort_name == "cohort_2_18_to_64") |>
    dplyr::pull("cohort_definition_id")

  # cohort_1: both entries stay in the initial 0 to 17 band; 18 to 64 is empty
  expect_identical(
    cdm$multi_first |>
      dplyr::filter(.data$cohort_definition_id == .env$id_mf_1a) |>
      dplyr::collect() |>
      dplyr::arrange(.data$cohort_start_date) |>
      dplyr::pull("extra_column"),
    c(101, 102)
  )
  expect_true(collectCohort(cdm$multi_first, id_mf_1b) |> nrow() == 0)

  att_mf_1a <- attrition(cdm$multi_first) |>
    dplyr::filter(.data$cohort_definition_id == .env$id_mf_1a) |>
    dplyr::arrange(.data$reason_id)
  expect_true(all(att_mf_1a$number_records == c(2, 2)))
  expect_true(all(att_mf_1a$number_subjects == c(1, 1)))
  expect_true(all(att_mf_1a$excluded_records == c(0, 0)))
  expect_true(all(att_mf_1a$excluded_subjects == c(0, 0)))

  att_mf_1b <- attrition(cdm$multi_first) |>
    dplyr::filter(.data$cohort_definition_id == .env$id_mf_1b) |>
    dplyr::arrange(.data$reason_id)
  expect_true(all(att_mf_1b$number_records == c(2, 0)))
  expect_true(all(att_mf_1b$number_subjects == c(1, 0)))
  expect_true(all(att_mf_1b$excluded_records == c(0, 2)))
  expect_true(all(att_mf_1b$excluded_subjects == c(0, 1)))

  # cohort_2: first entry is scoped per cohort_definition_id (age 18, not 15 from cohort_1)
  expect_true(collectCohort(cdm$multi_first, id_mf_2a) |> nrow() == 0)
  expect_identical(
    cdm$multi_first |>
      dplyr::filter(.data$cohort_definition_id == .env$id_mf_2b) |>
      dplyr::pull("extra_column"),
    201
  )

  # invalid atFirst
  expect_error(
    stratifyByAgeGroup(
      cdm$cohort_multi_entry,
      ageGroup = ageGroups,
      atFirst = "yes",
      name = "invalid_flag"
    )
  )

  # invalid ageGroup definitions (multiple schemes or overlapping bands)
  expect_error(
    stratifyByAgeGroup(
      cdm$cohort1,
      ageGroup = list(
        "scheme1" = list(c(0, 17), c(18, Inf)),
        "scheme2" = list(c(0, 50), c(51, Inf))
      ),
      name = "invalid_ag"
    )
  )
  expect_error(
    stratifyByAgeGroup(
      cdm$cohort1,
      ageGroup = list(c(0, 20), c(15, 64)),
      name = "overlap_ag"
    )
  )

  # invalid cohortId and empty cohort table
  expect_warning(expect_warning(
    cdm$invalid_age <- stratifyByAgeGroup(
      cdm$cohort1,
      ageGroup = ageGroups,
      cohortId = 99L,
      name = "invalid_age"
    )
  ))
  expect_true(cdm$invalid_age |> dplyr::tally() |> dplyr::pull("n") == 0)

  cdm <- omopgenerics::emptyCohortTable(cdm, "empty_cohort")
  expect_warning(expect_warning(
    cdm$empty_cohort <- stratifyByAgeGroup(cdm$empty_cohort, ageGroup = ageGroups)
  ))
  expect_true(cdm$empty_cohort |> dplyr::tally() |> dplyr::pull("n") == 0)

  # overwrite input cohort when name is omitted
  expect_message(expect_warning(
    cdm$cohort1 <- stratifyByAgeGroup(cdm$cohort1, ageGroup = ageGroups)
  ))
  expect_true(cdm$cohort1 |> settings() |> nrow() == 8)

  # no lingering intermediate tables
  expect_true(sum(grepl("og", omopgenerics::listSourceTables(cdm))) == 0)

  # test indexes
  if (dbToTest == "postgres CDMConnector") {
    expect_true(
      DBI::dbGetQuery(
        CDMConnector::cdmCon(cdm),
        "SELECT * FROM pg_indexes WHERE tablename = 'coco_test_cohort_age';"
      ) |>
        dplyr::pull("indexdef") ==
        "CREATE INDEX coco_test_cohort_age_subject_id_cohort_start_date_idx ON public.coco_test_cohort_age USING btree (subject_id, cohort_start_date)"
    )
  }

  dropCreatedTables(cdm = cdm)
})
