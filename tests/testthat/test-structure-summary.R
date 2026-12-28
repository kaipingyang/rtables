context("Summarizing table structure")

test_that("path summaries", {
  lyt <- make_big_lyt()

  tbl <- build_table(lyt, rawdat)

  capture.output(cpathsum <- col_paths_summary(tbl))

  arm1tmp <- c("ARM", "ARM1")
  arm2tmp <- c("ARM", "ARM2")
  expect_identical(
    cpathsum,
    data.frame(
      label = c(
        "ARM1", "Male", "Female",
        "ARM2", "Male", "Female"
      ),
      path = I(list(
        arm1tmp,
        c(arm1tmp, c("SEX", "M")),
        c(arm1tmp, c("SEX", "F")),
        arm2tmp,
        c(arm2tmp, c("SEX", "M")),
        c(arm2tmp, c("SEX", "F"))
      )),
      stringsAsFactors = FALSE
    )
  )

  cpval <- col_paths(tbl)
  ## cpval doesn't contain the non-leaf paths
  expect_identical(cpval, cpathsum$path[-c(1, 4)])

  capture.output(rpathsum <- row_paths_summary(tbl))

  ## defined in setup-fakedata.R
  expect_identical(
    complx_lyt_rnames,
    rpathsum$label
  )

  expect_identical(
    row_paths(tbl),
    rpathsum$path
  )
})

test_that("vars_in_layout works", {
  lyt <- make_big_lyt()
  vars <- vars_in_layout(lyt)
  expect_identical(
    vars,
    c(
      "ARM", # split_cols_by
      "SEX", # split_cols_by
      "gend_label", # split_cols_by labels_var
      "RACE", # split_rows_by
      "ethn_label", # split_rows_by labels_var
      "FACTOR2", # split_rows_by
      "fac2_label", # split_rows_by labels_var
      "AGE", # analyze
      "VAR3"
    ) # analyze
  )

  expect_identical(
    vars_in_layout(ManualSplit(c("A", "B"), label = "stuff")),
    character()
  )
})

test_that("the stored column data.frame is used when present and dropped by setters", {
  lyt <- basic_table(show_colcounts = TRUE) |>
    split_cols_by("ARM") |>
    split_cols_by("SEX", split_fun = keep_split_levels(c("F", "M"))) |>
    split_rows_by("RACE") |>
    analyze("AGE")
  tbl <- build_table(lyt, ex_adsl)
  ## build_table() fills it before tabulating; here it is filled on the finished table
  col_info(tbl) <- update_col_df_cache(col_info(tbl))
  expect_false(is.null(col_info(tbl)@col_df_cache))

  ## stored copy absent or identical to the computed one
  expect_in_sync <- function(x) {
    cinfo <- if (is(x, "VTableNodeInfo")) col_info(x) else x
    if (is(cinfo, "InstantiatedColumnInfo") && !is.null(cinfo@col_df_cache)) {
      expect_identical(cinfo@col_df_cache, make_col_df(x, visible_only = FALSE))
    }
    expect_identical(col_df(x), make_col_df(x, visible_only = FALSE))
    expect_identical(col_df(x, visible_only = TRUE), make_col_df(x, visible_only = TRUE))
    expect_identical(col_paths(x), make_col_df(x, visible_only = TRUE)$path)
  }

  expect_in_sync(tbl)
  expect_in_sync(col_info(tbl))
  expect_in_sync(coltree(tbl))

  x <- tbl
  col_counts(x) <- seq_len(ncol(x))
  expect_null(col_info(x)@col_df_cache)
  expect_in_sync(x)

  x <- tbl
  colcount_format(x) <- "N=xx"
  expect_null(col_info(x)@col_df_cache)
  expect_in_sync(x)

  x <- tbl
  colcount_visible(x, c("ARM", "A: Drug X")) <- FALSE
  expect_null(col_info(x)@col_df_cache)
  expect_in_sync(x)

  x <- tbl
  fnotes_at_path(x, rowpath = NULL, colpath = c("ARM", "A: Drug X")) <- "a column footnote"
  expect_null(col_info(x)@col_df_cache)
  expect_in_sync(x)

  x <- tbl
  top_left(x) <- "top left"
  col_total(x) <- 99L
  colcount_na_str(x) <- "-"
  table_inset(x) <- 2L
  expect_in_sync(x)

  expect_in_sync(rm_all_colcounts(tbl))
  expect_in_sync(tbl[, 1:3])
  expect_in_sync(tbl[1:4, ])
  expect_in_sync(cbind_rtables(tbl, tbl))

  x <- tbl
  x@col_info@col_df_cache <- NULL
  expect_in_sync(x)
})
