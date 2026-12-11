test_that("encode_chars_to_int preserves declared factor and ordered factor levels", {
  df <- tibble::tibble(
    EVENT_START_STATUS = factor(
      c("Active", "Pending", "Active"),
      levels = c("Pending", "Active", "Archived")
    ),
    EVENT_FINAL_SEVERITY = ordered(
      c("High", "Low", "High"),
      levels = c("Low", "Medium", "High")
    )
  )

  res <- encode_chars_to_int(df)

  expect_identical(res$encoded$EVENT_START_STATUS, c("2", "1", "2"))
  expect_identical(res$encoded$EVENT_FINAL_SEVERITY, c("3", "1", "3"))

  expect_identical(
    res$codebook,
    tibble::tibble(
      VARIABLE = c(
        rep("EVENT_START_STATUS", 3L),
        rep("EVENT_FINAL_SEVERITY", 3L)
      ),
      TEXT_LABEL = c("Pending", "Active", "Archived", "Low", "Medium", "High"),
      INTEGER_CODE = c(1L, 2L, 3L, 1L, 2L, 3L)
    )
  )
})

test_that("encode_chars_to_int retains unused factor levels in codebook", {
  df <- tibble::tibble(
    EVENT_START_CAUSE = factor(
      c("OnlyUsed"),
      levels = c("UnusedFirst", "OnlyUsed", "UnusedLast")
    )
  )

  res <- encode_chars_to_int(df)

  expect_identical(res$encoded$EVENT_START_CAUSE, "2")
  expect_identical(
    res$codebook,
    tibble::tibble(
      VARIABLE = rep("EVENT_START_CAUSE", 3L),
      TEXT_LABEL = c("UnusedFirst", "OnlyUsed", "UnusedLast"),
      INTEGER_CODE = 1:3
    )
  )
})

test_that("encode_chars_to_int leaves genuine NA values unencoded", {
  df <- tibble::tibble(
    EVENT_START_CHAR = c("Zebra", NA_character_, "Alpha", "Zebra"),
    EVENT_START_FAC = factor(c("b", NA, "a", "b"), levels = c("b", "a")),
    EVENT_FINAL_ORD = ordered(c(NA, "High", "Low", NA), levels = c("Low", "High")),
    EVENT_FINAL_NA_LVL = factor(c("x", NA, "x", "x"), levels = c("x", "y"), exclude = NULL),
    EVENT_START_ALL_NA = c(NA_character_, NA_character_, NA_character_, NA_character_)
  )

  res <- encode_chars_to_int(df)

  expect_identical(res$encoded$EVENT_START_CHAR, c("2", NA_character_, "1", "2"))
  expect_identical(res$encoded$EVENT_START_FAC, c("1", NA_character_, "2", "1"))
  expect_identical(res$encoded$EVENT_FINAL_ORD, c(NA_character_, "2", "1", NA_character_))
  expect_identical(res$encoded$EVENT_FINAL_NA_LVL, c("1", NA_character_, "1", "1"))
  expect_identical(res$encoded$EVENT_START_ALL_NA, rep(NA_character_, 4L))

  expect_false(anyNA(res$codebook$TEXT_LABEL))
  expect_false("EVENT_START_ALL_NA" %in% res$codebook$VARIABLE)
  expect_identical(
    res$codebook$TEXT_LABEL[res$codebook$VARIABLE == "EVENT_START_CHAR"],
    c("Alpha", "Zebra")
  )
  expect_identical(
    res$codebook$TEXT_LABEL[res$codebook$VARIABLE == "EVENT_FINAL_NA_LVL"],
    c("x", "y")
  )
})

test_that("encode_chars_to_int sorts character columns alphabetically", {
  df <- tibble::tibble(
    EVENT_FINAL_REASON = c("Transferred", "Completed", "Dropout", "Completed")
  )

  res <- encode_chars_to_int(df)

  expect_identical(res$encoded$EVENT_FINAL_REASON, c("3", "1", "2", "1"))
  expect_identical(
    res$codebook,
    tibble::tibble(
      VARIABLE = rep("EVENT_FINAL_REASON", 3L),
      TEXT_LABEL = c("Completed", "Dropout", "Transferred"),
      INTEGER_CODE = 1:3
    )
  )
})

test_that("encode_chars_to_int restricts encoding to character and factor columns", {
  df <- tibble::tibble(
    PERSON_ID = 1:3,
    EVENT_START_NUM = c(10.5, 20.5, 30.5),
    EVENT_FINAL_INT = c(1L, 2L, 3L),
    EVENT_START_DATE = as.Date(c("2026-01-01", "2026-01-02", "2026-01-03")),
    EVENT_FINAL_DAY = c("Mon", "Tue", "Wed"),
    EVENT_START_STATUS = c("B", "A", "B")
  )

  # Default selection: only EVENT_START_STATUS is categorical matching START|FINAL without DATE|DAY
  res_default <- encode_chars_to_int(df)
  expect_identical(res_default$encoded$EVENT_START_NUM, df$EVENT_START_NUM)
  expect_identical(res_default$encoded$EVENT_FINAL_INT, df$EVENT_FINAL_INT)
  expect_identical(res_default$encoded$EVENT_START_DATE, df$EVENT_START_DATE)
  expect_identical(res_default$encoded$EVENT_FINAL_DAY, df$EVENT_FINAL_DAY)
  expect_identical(res_default$encoded$EVENT_START_STATUS, c("2", "1", "2"))
  expect_identical(unique(res_default$codebook$VARIABLE), "EVENT_START_STATUS")

  # Explicit tidyselect including numeric columns: numeric columns are still excluded
  res_explicit <- encode_chars_to_int(
    df,
    cols = c(EVENT_START_NUM, EVENT_FINAL_INT, EVENT_FINAL_DAY)
  )
  expect_identical(res_explicit$encoded$EVENT_START_NUM, df$EVENT_START_NUM)
  expect_identical(res_explicit$encoded$EVENT_FINAL_INT, df$EVENT_FINAL_INT)
  expect_identical(res_explicit$encoded$EVENT_FINAL_DAY, c("1", "2", "3"))
  expect_identical(unique(res_explicit$codebook$VARIABLE), "EVENT_FINAL_DAY")

  # Selecting only numeric columns returns df unchanged and an empty codebook
  res_num_only <- encode_chars_to_int(df, cols = c(PERSON_ID, EVENT_START_NUM))
  expect_identical(res_num_only$encoded, df)
  expect_identical(nrow(res_num_only$codebook), 0L)
})
