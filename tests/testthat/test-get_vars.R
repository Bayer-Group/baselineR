test_that("get_vars_* helpers work with ADSL demo_data", {
  data <- demo_data

  expect_equal(
    get_vars_numeric(data),
    c(
      "TRT01PN",
      "TRT01AN",
      "TRTDUR",
      "AVGDD",
      "CUMDOSE",
      "AGE",
      "AGEGR1N",
      "RACEN",
      "BMIBL",
      "HEIGHTBL",
      "WEIGHTBL",
      "EDUCLVL",
      "DURDIS",
      "VISNUMEN",
      "MMSETOT"
    )
  )

  expect_equal(
    get_vars_categorical(data),
    c(
      "STUDYID",
      "USUBJID",
      "SUBJID",
      "SITEID",
      "SITEGR1",
      "ARM",
      "TRT01P",
      "TRT01A",
      "AGEGR1",
      "AGEU",
      "RACE",
      "SEX",
      "ETHNIC",
      "SAFFL",
      "ITTFL",
      "EFFFL",
      "COMP8FL",
      "COMP16FL",
      "COMP24FL",
      "DISCONFL",
      "DSRAEFL",
      "DTHFL",
      "BMIBLGR1",
      "DURDSGR1",
      "RFSTDTC",
      "RFENDTC",
      "DCDECOD",
      "DCREASCD"
    )
  )

  expect_equal(
    get_vars_date(data),
    c("TRTSDT", "TRTEDT", "DISONSDT", "VISIT1DT", "RFENDT")
  )
})

test_that("get_vars_date detects Date columns", {
  data <- demo_data |>
    dplyr::mutate(collection_date = as.Date("2020-01-01") + dplyr::row_number())

  skip_if_not_installed("lubridate")

  expect_equal(
    get_vars_date(data),
    c("TRTSDT", "TRTEDT", "DISONSDT", "VISIT1DT", "RFENDT", "collection_date")
  )
})
