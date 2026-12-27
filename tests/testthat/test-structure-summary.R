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

test_that("make_col_df gives the same data.frame as rbind()ing one-row data.frames", {
  lyt <- basic_table(show_colcounts = TRUE) |>
    split_cols_by("ARM") |>
    split_cols_by("SEX", split_fun = keep_split_levels(c("F", "M"))) |>
    split_cols_by("STRATA1") |>
    analyze("AGE")
  tbl <- build_table(lyt, ex_adsl)
  fnotes_at_path(tbl, rowpath = NULL, colpath = c("ARM", "A: Drug X")) <- "a column footnote"

  one_row <- function(r) {
    data.frame(
      stringsAsFactors = FALSE,
      name = r$name, label = r$label, abs_pos = r$abs_pos, path = I(list(r$path)),
      pos_in_siblings = r$pos_in_siblings, n_siblings = r$n_siblings,
      leaf_indices = I(list(r$leaf_indices)), total_span = r$total_span,
      col_fnotes = I(list(r$col_fnotes)), n_col_fnotes = r$n_col_fnotes,
      col_count = r$col_count, ccount_visible = r$ccount_visible,
      ccount_format = r$ccount_format, ccount_na_str = r$ccount_na_str
    )
  }
  for (vo in c(TRUE, FALSE)) {
    recs <- inner_col_df(coltree(tbl),
      colwidths = NULL, visible_only = vo, colnum = 1L, sibpos = 1L, nsibs = 1L,
      na_str = "", global_cc_format = colcount_format(tbl)
    )
    expect_identical(make_col_df(tbl, visible_only = vo), do.call(rbind, lapply(recs, one_row)))
  }
})
