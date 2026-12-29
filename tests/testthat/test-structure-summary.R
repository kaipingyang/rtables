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
test_that("the stored column data.frame stays in sync with make_col_df()", {
  lyt <- basic_table(show_colcounts = TRUE) |>
    split_cols_by("ARM") |>
    split_cols_by("SEX", split_fun = keep_split_levels(c("F", "M"))) |>
    split_rows_by("RACE") |>
    analyze("AGE")
  tbl <- build_table(lyt, ex_adsl)
  expect_false(is.null(col_info(tbl)@col_df_cache))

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
  expect_in_sync(x)

  x <- tbl
  colcount_format(x) <- "N=xx"
  expect_in_sync(x)

  x <- tbl
  colcount_visible(x, c("ARM", "A: Drug X")) <- FALSE
  expect_in_sync(x)

  x <- tbl
  fnotes_at_path(x, rowpath = NULL, colpath = c("ARM", "A: Drug X")) <- "a column footnote"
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

  ## e.g. an object saved with an older version: computed on the fly, and still usable in a layout
  x <- tbl
  x@col_info@col_df_cache <- NULL
  expect_in_sync(x)
})

test_that("col_info<- passes a current column data.frame to every element of the table", {
  lyt <- basic_table(show_colcounts = TRUE) |>
    split_cols_by("ARM") |>
    split_cols_by("SEX", split_fun = keep_split_levels(c("F", "M"))) |>
    split_rows_by("RACE", split_fun = keep_split_levels(c("ASIAN", "WHITE"))) |>
    summarize_row_groups() |>
    split_rows_by("STRATA1") |>
    analyze("AGE")
  tbl <- build_table(lyt, ex_adsl)

  ## the table, every subtable and row, and every content table and content row
  all_elements <- function(x) {
    kids <- if (is(x, "VTableTree")) tree_children(x) else list()
    ct <- if (is(x, "TableTree") && nrow(content_table(x)) > 0) list(content_table(x)) else list()
    c(list(x), unlist(lapply(c(ct, kids), all_elements), recursive = FALSE))
  }
  expect_all_current <- function(x) {
    els <- all_elements(x)
    expect_gt(length(els), 5L)
    for (el in els) {
      cdf <- col_info(el)@col_df_cache
      expect_false(is.null(cdf))
      expect_identical(cdf, make_col_df(el, visible_only = FALSE))
      expect_identical(col_info(el), col_info(x))
    }
  }

  expect_all_current(tbl)
  expect_all_current(tbl[, 1:2])
  expect_all_current(tbl[1:6, 2:5])

  x <- tbl
  colcount_visible(x, c("ARM", "A: Drug X", "SEX", "F")) <- FALSE
  colcount_visible(x, c("ARM", "A: Drug X", "SEX", "M")) <- FALSE
  expect_all_current(x)

  x <- tbl
  colcount_format(x) <- "N=xx"
  expect_all_current(x)

  x <- tbl
  facet_colcount(x, c("ARM", "B: Placebo")) <- 7L
  expect_all_current(x)

  x <- tbl
  fnotes_at_path(x, rowpath = NULL, colpath = c("ARM", "C: Combination")) <- "a column footnote"
  expect_all_current(x)

  ## column information changed on its own (no table involved) and then set on the table
  cinfo <- col_info(tbl)
  ctree <- coltree(cinfo)
  colcount_visible(ctree, c("ARM", "B: Placebo", "SEX", "F")) <- FALSE
  colcount_visible(ctree, c("ARM", "B: Placebo", "SEX", "M")) <- FALSE
  coltree(cinfo) <- ctree
  expect_null(cinfo@col_df_cache)
  expect_identical(col_df(cinfo), make_col_df(cinfo, visible_only = FALSE))
  x <- tbl
  col_info(x) <- cinfo
  expect_all_current(x)
  expect_identical(col_df(x)$ccount_visible, make_col_df(cinfo, visible_only = FALSE)$ccount_visible)
  expect_false(identical(col_df(x), col_df(tbl)))

  ## column information with no stored column data.frame (e.g. saved with an older version)
  cinfo <- col_info(tbl)
  cinfo@col_df_cache <- NULL
  x <- tbl
  col_info(x) <- cinfo
  expect_all_current(x)
})
