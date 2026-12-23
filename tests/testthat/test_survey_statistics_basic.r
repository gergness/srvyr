context("Quick tests for basic summary stats (mean / total)")

library(srvyr)
library(survey)
source("utilities.R")

data(api)
dstrata <- apistrat %>%
  as_survey_design(strata = stype, weights = pw)

df_test <- 30

################################################################################
# survey_mean
out_survey <- svymean(~api99, dstrata, deff = TRUE)

out_srvyr <- dstrata %>%
  summarise(survey_mean = survey_mean(api99))

test_that("survey_mean works for ungrouped surveys - no ci (with se)",
          expect_equal(unname(unlist(as.data.frame(out_survey)[, 1:2])),
                       unname(unlist(out_srvyr))))

out_srvyr_vartypeNULL <- dstrata %>%
  summarise(api_mean = survey_mean(api99, vartype = NULL))

test_that("survey_mean works for ungrouped surveys - with vartype = NULL",
          expect_equal(as.data.frame(out_survey)[, 1],
                       unname(unlist(out_srvyr_vartypeNULL))))

out_srvyr <- dstrata %>%
  summarise(survey_mean = survey_mean(api99, deff = TRUE, vartype = "ci", df = df_test))

test_that("deff works for ungrouped survey mean",
          expect_equal(c(out_survey[[1]],  deff(out_survey)[[1]]),
                       c(out_srvyr[["survey_mean"]][[1]], out_srvyr[["survey_mean_deff"]][[1]])))

test_that("df works for ungrouped survey mean",
          expect_equal(confint(out_survey, df = df_test)[c(1, 2)],
                       c(out_srvyr[["survey_mean_low"]][[1]], out_srvyr[["survey_mean_upp"]][[1]])))


out_survey <- svytotal(~api99, dstrata, deff = TRUE)

out_srvyr <- dstrata %>%
  summarise(survey_tot = survey_total(api99, deff = TRUE, vartype = "ci", df = df_test))

test_that("deff works for ungrouped survey total",
          expect_equal(c(out_survey[[1]], deff(out_survey)[[1]]),
                       c(out_srvyr[["survey_tot"]][[1]], out_srvyr[["survey_tot_deff"]][[1]])))

test_that("df works for ungrouped survey total",
          expect_equal(confint(out_survey, df = df_test)[c(1, 2)],
                       c(out_srvyr[["survey_tot_low"]][[1]], out_srvyr[["survey_tot_upp"]][[1]])))


temp_survey <- svyby(~api99, ~stype, dstrata, svymean, deff = TRUE, vartype = c("se", "ci"))
out_survey <- temp_survey %>%
  data.frame() %>%
  tibble::as_tibble() %>%
  rename(survey_mean = api99, survey_mean_se = se, survey_mean_low = ci_l,
         survey_mean_upp = ci_u, survey_mean_deff = `DEff.api99`)

out_srvyr <- dstrata %>%
  group_by(stype) %>%
  summarise(survey_mean = survey_mean(api99))

test_that("survey_mean works for grouped surveys - no ci (with se)",
          expect_df_equal(select(out_survey, stype, survey_mean, survey_mean_se),
                          out_srvyr))

out_srvyr_vartypeNULL <- dstrata %>%
  group_by(stype) %>%
  summarise(survey_mean = survey_mean(api99, vartype = NULL))

test_that("survey_mean works for grouped surveys - with vartype=NULL",
          expect_df_equal(select(out_survey, stype, survey_mean),
                          out_srvyr_vartypeNULL))

out_srvyr <- dstrata %>%
  group_by(stype) %>%
  summarise(survey_mean = survey_mean(api99, deff = TRUE, vartype = "ci", df = df_test))

sv_ci <- confint(temp_survey, df = df_test)
out_survey$survey_mean_low <- unname(sv_ci[, 1])
out_survey$survey_mean_upp <- unname(sv_ci[, 2])


test_that("deff and df work for grouped survey mean",
          expect_df_equal(out_srvyr,
                          select(out_survey, -survey_mean_se)))

################################################################################
# survey_total
out_survey <- svytotal(~api99, dstrata, deff = TRUE) %>%
  {cbind(as.data.frame(.),
         confint(., df = degf(dstrata)))} %>%
  as_tibble() %>%
  setNames(c("survey_total", "survey_total_se", "survey_total_deff",
             "survey_total_low", "survey_total_upp"))

out_srvyr <- dstrata %>%
  summarise(survey_total = survey_total(api99))

test_that("survey_total works for ungrouped surveys - no ci (with se)",
          expect_df_equal(select(out_survey, survey_total, survey_total_se),
                          out_srvyr))

out_srvyr <- dstrata %>%
  summarise(survey_total = survey_total(api99, vartype = "ci"))

test_that("survey_total works for ungrouped surveys - ci",
          expect_df_equal(select(out_survey, survey_total,
                                 survey_total_low, survey_total_upp),
                          out_srvyr))

out_srvyr_vartypeNULL <- dstrata %>%
  summarise(survey_total = survey_total(api99, vartype = NULL))

test_that("survey_total works for ungrouped surveys - with vartype = NULL",
          expect_df_equal(select(out_survey, survey_total),
                          out_srvyr_vartypeNULL))

temp_survey <- svyby(~api99, ~stype, dstrata, svytotal, deff = TRUE, vartype = c("se", "ci"))
out_survey <- temp_survey %>%
  data.frame() %>%
  tibble::as_tibble() %>%
  rename(survey_total = api99, survey_total_se = se,
         survey_total_low = ci_l, survey_total_upp = ci_u,
         survey_total_deff = `DEff.api99`)

out_srvyr <- dstrata %>%
  group_by(stype) %>%
  summarise(survey_total = survey_total(api99))

test_that("survey_total works for grouped surveys - no ci (with se)",
          expect_df_equal(select(out_survey, stype, survey_total, survey_total_se),
                          out_srvyr))

out_srvyr_vartypeNULL <- dstrata %>%
  group_by(stype) %>%
  summarise(survey_total = survey_total(api99, vartype = NULL))

test_that("survey_total works for grouped surveys - with vartype=NULL",
          expect_df_equal(select(out_survey, stype, survey_total),
                          out_srvyr_vartypeNULL))

sv_ci <- confint(temp_survey, df = df_test)
out_survey$survey_total_low <- unname(sv_ci[, 1])
out_survey$survey_total_upp <- unname(sv_ci[, 2])

out_srvyr <- dstrata %>%
  group_by(stype) %>%
  summarise(survey_total = survey_total(api99, deff = TRUE, vartype = "ci", df = df_test))

test_that("deff and df work for grouped survey total",
          expect_df_equal(out_srvyr,
                          select(out_survey, -survey_total_se)))

test_that("survey_mean returns NaN instead of 0 for all-NA and empty subsets (#209)", {
  df <- tibble::tibble(
    group = c("A", "A", "A", "B", "B", "B"),
    x = c(1, 0, 1, NA_real_, NA_real_, NA_real_),
    psu = 1:6,
    w = rep(1, 6)
  )
  svy <- as_survey_design(df, psu, weights = w)

  res_grouped <- svy %>%
    group_by(group) %>%
    summarise(m = survey_mean(x, na.rm = TRUE))

  expect_equal(res_grouped$m, c(2 / 3, NaN))
  expect_true(is.nan(res_grouped$m[2]))
  expect_true(is.nan(res_grouped$m_se[2]))
  expect_type(res_grouped$m, "double")
  expect_type(res_grouped$m_se, "double")

  res_all_vartypes <- svy %>%
    group_by(group) %>%
    summarise(
      m = survey_mean(
        x,
        na.rm = TRUE,
        vartype = c("se", "ci", "var", "cv"),
        level = c(0.9, 0.95),
        deff = TRUE
      )
    )

  expect_equal(
    names(res_all_vartypes),
    c("group", "m", "m_se", "m_low90", "m_upp90", "m_low95", "m_upp95", "m_var", "m_cv", "m_deff")
  )
  expect_true(all(vapply(res_all_vartypes[2, -1], is.nan, logical(1))))

  res_vartype_null <- svy %>%
    group_by(group) %>%
    summarise(m = survey_mean(x, na.rm = TRUE, vartype = NULL))

  expect_equal(names(res_vartype_null), c("group", "m"))
  expect_true(is.nan(res_vartype_null$m[2]))

  res_ungrouped <- svy %>%
    filter(group == "B") %>%
    summarise(m = survey_mean(x, na.rm = TRUE))

  expect_true(is.nan(res_ungrouped$m))
  expect_true(is.nan(res_ungrouped$m_se))

  res_empty_group <- svy %>%
    group_by(group) %>%
    filter(!is.na(x), .preserve = TRUE) %>%
    summarise(m = survey_mean(x, na.rm = TRUE))

  expect_true(is.nan(res_empty_group$m[2]))
  expect_true(is.nan(res_empty_group$m_se[2]))

  res_prop <- svy %>%
    group_by(group) %>%
    summarise(m = survey_mean(x, na.rm = TRUE, proportion = TRUE, vartype = c("se", "ci")))

  expect_true(is.nan(res_prop$m[2]))
  expect_true(is.nan(res_prop$m_se[2]))
  expect_true(is.nan(res_prop$m_low[2]))
  expect_true(is.nan(res_prop$m_upp[2]))

  res_prop_narm_false <- svy %>%
    group_by(group) %>%
    summarise(m = survey_mean(x, na.rm = FALSE, proportion = TRUE))

  expect_true(is.na(res_prop_narm_false$m[2]))
  expect_true(is.na(res_prop_narm_false$m_se[2]))

  svy_rep <- as_survey_rep(svy, type = "JK1")
  res_rep <- svy_rep %>%
    group_by(group) %>%
    summarise(m = survey_mean(x, na.rm = TRUE))

  expect_equal(res_rep$m, c(2 / 3, NaN))
  expect_true(is.nan(res_rep$m_se[2]))

  svy_zero_w <- tibble::tibble(
    group = c("A", "A", "B", "B"),
    x = c(1, NA_real_, 5, NA_real_),
    psu = 1:4,
    w = c(1, 1, 0, 1)
  ) %>%
    as_survey_design(psu, weights = w) %>%
    as_survey_rep(type = "JK1")

  res_zero_w <- suppressWarnings(
    svy_zero_w %>%
      group_by(group) %>%
      summarise(m = survey_mean(x, na.rm = TRUE))
  )

  expect_equal(res_zero_w$m, c(1, NaN))
  expect_true(is.nan(res_zero_w$m_se[2]))

  res_genuine_zero <- tibble::tibble(x = c(0, 0, 0), psu = 1:3, w = c(1, 1, 1)) %>%
    as_survey_design(psu, weights = w) %>%
    summarise(m = survey_mean(x, na.rm = TRUE))

  expect_equal(res_genuine_zero$m, 0)
  expect_equal(res_genuine_zero$m_se, 0)

  expect_error(
    svy %>% summarise(m = survey_mean(NULL, na.rm = TRUE)),
    "__SRVYR_TEMP_VAR__"
  )
})
