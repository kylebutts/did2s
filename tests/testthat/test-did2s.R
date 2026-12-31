## test-did2s.R ----------------------------------------------------------------
## Kyle Butts, CU Boulder Economics
##
## Test did2s function

data(df_hom, package = "did2s")
data(castle, package = "did2s")

# Add random U(0, 1) variable
df_hom$temp = as.numeric(runif(nrow(df_hom)) > 0.5)

test_that("estimation runs", {
  # Static
  expect_error(
    did2s(
      data = df_hom,
      yname = "dep_var",
      first_stage = ~ 0 | unit + year,
      second_stage = ~ i(treat, ref = FALSE),
      treatment = "treat",
      cluster_var = "state"
    ),
    NA
  )
  # Event Study
  expect_error(
    did2s(
      data = df_hom,
      yname = "dep_var",
      first_stage = ~ 0 | unit + year,
      second_stage = ~ i(rel_year, ref = Inf),
      treatment = "treat",
      cluster_var = "state"
    ),
    NA
  )
  # Weighted
  expect_error(
    did2s(
      data = df_hom,
      yname = "dep_var",
      first_stage = ~ 0 | unit + year,
      second_stage = ~ i(treat, ref = FALSE),
      weight = "weight",
      treatment = "treat",
      cluster_var = "state"
    ),
    NA
  )
  # Castle data
  expect_error(
    did2s(
      data = castle,
      yname = "l_homicide",
      first_stage = ~ 0 | state + year,
      second_stage = ~ i(post, ref = 0),
      treatment = "post",
      cluster_var = "state",
      weights = "popwt"
    ),
    NA
  )
  # Interacted FEs
  expect_error(
    did2s(
      data = df_hom,
      yname = "dep_var",
      first_stage = ~ 0 | unit + temp^year,
      second_stage = ~ i(treat, ref = FALSE),
      weight = "weight",
      treatment = "treat",
      cluster_var = "state"
    ),
    NA
  )
})

test_that("estimates match previous runs", {
  static = did2s(
    data = df_hom,
    yname = "dep_var",
    first_stage = ~ 0 | unit + year,
    second_stage = ~ i(treat, ref = FALSE),
    treatment = "treat",
    cluster_var = "state"
  )

  expect_true(abs(coef(static) - 2.004653) < 0.0001, )
  expect_true(abs(se(static) - 0.02023667) < 0.0001, )
})


test_that("parameter checking works", {
  # Treatment not 0/1 or T/F
  expect_error(
    did2s(
      data = df_hom,
      yname = "dep_var",
      first_stage = ~ 0 | unit + year,
      second_stage = ~ i(treat, ref = FALSE),
      weight = "weight",
      treatment = "state",
      cluster_var = "state"
    )
  )
})

test_that("standard errors use the full first-stage sample", {
  # Never-treated units only enter the first stage if `rel_year` is missing.
  # This gives the same estimator as using them as the reference group.
  castle$rel_na <- ifelse(castle$effyear == 0, NA, castle$year - castle$effyear)
  castle$rel_inf <- ifelse(is.na(castle$rel_na), Inf, castle$rel_na)

  for (weights in list(NULL, "popwt")) {
    est <- function(second_stage, vcov_method) {
      did2s(
        data = castle,
        yname = "l_homicide",
        first_stage = ~ 0 | state + year,
        second_stage = second_stage,
        treatment = "post",
        cluster_var = "state",
        weights = weights,
        vcov_method = vcov_method
      )
    }
    for (vcov_method in c("sparse", "matrix_free")) {
      es_na <- est(~ i(rel_na), vcov_method)
      es_inf <- est(~ i(rel_inf, ref = Inf), vcov_method)

      expect_equal(unname(coef(es_na)), unname(coef(es_inf)))
      expect_equal(unname(vcov(es_na)), unname(vcov(es_inf)))
    }
  }
})

test_that("standard errors are right when treatment is missing", {
  # e.g. `year >= effyear` with a missing `effyear` for never-treated units
  castle$tr <- as.integer(
    castle$year >= ifelse(castle$effyear == 0, NA, castle$effyear)
  )
  # and single missing rows in states that stay in both stages
  castle$tr[seq(5, nrow(castle), by = 17)] <- NA
  castle$rel <- ifelse(castle$effyear == 0, Inf, castle$year - castle$effyear)
  est <- function(data, second_stage) {
    did2s(
      data = data,
      yname = "l_homicide",
      first_stage = ~ 0 | state + year,
      second_stage = second_stage,
      treatment = "tr",
      cluster_var = "state"
    )
  }
  same <- function(a, b, second_stage) {
    a <- est(a, second_stage)
    b <- est(b, second_stage)
    expect_equal(coef(a), coef(b))
    expect_equal(se(a), se(b))
  }
  same(castle, castle[!is.na(castle$tr), ], ~ i(tr, ref = 0))

  # If the second stage does not use the treatment, these rows are only left
  # out of the first stage, like treated rows
  treated <- castle
  treated$tr[is.na(treated$tr)] <- 1L
  same(castle, treated, ~ i(rel, ref = c(-1, Inf)))
})
