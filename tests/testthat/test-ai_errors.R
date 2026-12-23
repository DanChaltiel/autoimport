
test_that("autoimport warnings", {
  ai = test_autoimport(files="sample_funs2.R") %>%
    suppressMessages() %>%
    expect_classed_conditions(warning_class=c("autoimport_duplicate_warn",
                                              "autoimport_fun_not_in_desc_warn",
                                              "autoimport_fun_not_found_warn"))

  target_dir = attr(ai, "target_dir")
  target_file = path(target_dir, "sample_funs2.R")
  expect_true(file_exists(target_dir))

  #test output
  out1 = readLines(target_file)
  expect_in(c("#this is", "#a trailing comment"), out1)

  test_autoimport(files="sample_funs.R",
                  bad_ns=TRUE,
                  verbose=0) %>%
    suppressMessages() %>%
    expect_classed_conditions(warning_class="autoimport_namespace_dup_warn")
})


test_that("autoimport errors", {
  test_autoimport(files="sample_error.R") %>%
    suppressMessages() %>%
    expect_warning(class="autoimport_duplicate_warn") %>%
    expect_error(class="autoimport_conflict_import_private_error")
})

test_that("duplicate importFrom in NAMESPACE works end-to-end", {
  tmp = path(tempdir(), paste0("autoimport_dup_ns_", format(Sys.time(), "%Y%m%d_%H%M%S")))
  on.exit(unlink(tmp, recursive=TRUE), add=TRUE)
  dir_create(path(tmp, "R"))
  writeLines(c(
    "Package: dupnstest",
    "Version: 0.1.0",
    "Imports: broom, generics, dplyr, stats"
  ), path(tmp, "DESCRIPTION"))
  writeLines(c(
    "importFrom(broom,tidy)",
    "importFrom(generics,tidy)",
    "importFrom(dplyr,lag)",
    "importFrom(dplyr,lag)",
    "importFrom(stats,lag)"
  ), path(tmp, "NAMESPACE"))
  writeLines(c(
    "f_prefixed <- function(x) {",
    "  broom::tidy(x)",
    "  generics::tidy(x)",
    "}",
    "f_unprefixed <- function(x) {",
    "  tidy(x)",
    "}",
    "f_inner <- function(x) {",
    "  lag <- function(y) y",
    "  lag(x)",
    "}"
  ), path(tmp, "R", "funs.R"))

  rlang::local_options(
    autoimport_testing_dont_ask_select_first = TRUE,
    autoimport_testing_ask_save_importlist = 2
  )

  ai = autoimport(
    root=tmp,
    namespace_file=path(tmp, "NAMESPACE"),
    description_file=path(tmp, "DESCRIPTION"),
    use_cache=FALSE,
    verbose=0
  ) %>%
    suppressMessages() %>%
    expect_classed_conditions(warning_class="autoimport_namespace_dup_warn")

  out = readLines(path(attr(ai, "target_dir"), "funs.R"))
  expect_imported(out, "(broom|generics)", "tidy")
  expect_equal(sum(str_detect(out, "^#' ?@importFrom (broom|generics) tidy$")), 1L)
  expect_false("f_prefixed" %in% ai$source_fun)
  expect_not_imported(out, ".*", "lag")

  lag_row = ai %>% filter(source_fun == "f_inner", fun == "lag")
  expect_equal(nrow(lag_row), 1L)
  expect_equal(lag_row$action, "nothing")
  expect_equal(lag_row$pkg, "inner")
  expect_equal(lag_row$pkg_str, "inner")
  expect_equal(nrow(lag_row$pkgs[[1]]), 1L)

  #identical duplicate importFrom from the same package should not warn
  writeLines(c(
    "importFrom(broom,tidy)",
    "importFrom(broom,tidy)"
  ), path(tmp, "NAMESPACE"))
  autoimport(
    root=tmp,
    namespace_file=path(tmp, "NAMESPACE"),
    description_file=path(tmp, "DESCRIPTION"),
    use_cache=FALSE,
    verbose=0
  ) %>%
    suppressMessages() %>%
    expect_classed_conditions()
})
