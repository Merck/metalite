x <- default_apply(adam_mapping(name = "apat"))

test_that("defalut values for name=apata", {
  expect_equal(
    c(x$name, x$id, x$group, x$var, x$subset, x$label),
    c("apat", "USUBJID", NULL, NULL, NULL, "All Participants as Treated")
  )
})

y <- default_apply(adam_mapping(name = "apr"))

test_that("defalut values for name=apr", {
  expect_equal(
    c(y$name, y$id, y$group, y$var, y$subset, y$label),
    c("apr", "USUBJID", NULL, NULL, NULL, "All Participants Randomized")
  )
})

z <- default_apply(adam_mapping(name = "apt"))

test_that("defalut values for name=apt", {
  expect_equal(
    c(z$name, z$id, z$group, z$var, z$subset, z$label),
    c("apt", "USUBJID", NULL, NULL, NULL, "All Participants Treated")
  )
})

a <- default_apply(adam_mapping(name = "asat"))

test_that("defalut values for name=asat", {
  expect_equal(
    c(a$name, a$id, a$group, a$var, a$subset, a$label),
    c("asat", "USUBJID", NULL, NULL, NULL, "All Subjects as Treated")
  )
})

b <- default_apply(adam_mapping(name = "asr"))

test_that("defalut values for name=asr", {
  expect_equal(
    c(b$name, b$id, b$group, b$var, b$subset, b$label),
    c("asr", "USUBJID", NULL, NULL, NULL, "All Subjects Randomized")
  )
})

c <- default_apply(adam_mapping(name = "ast"))

test_that("defalut values for name=ast", {
  expect_equal(
    c(c$name, c$id, c$group, c$var, c$subset, c$label),
    c("ast", "USUBJID", NULL, NULL, NULL, "All Subjects Treated")
  )
})

test_that("noninj0rel selects drug-related non-injection-site events", {
  adsl <- data.frame(
    USUBJID = c("01", "02"),
    TRT01A = factor(c("A", "B"), levels = c("A", "B")),
    SAFFL = c("Y", "Y")
  )
  adae <- data.frame(
    USUBJID = c("01", "01", "01", "02", "02"),
    TRTA = factor(c("A", "A", "A", "B", "B"), levels = c("A", "B")),
    AEDECOD = c("AE1", "AE2", "AE3", "AE4", "AE5"),
    AEBODSYS = rep("SOC1", 5),
    AECAT = c("I", "i", "OTHER", NA, "OTHER"),
    AREL = c("Y", "Y", "Y", "Y", "N")
  )

  meta <- meta_adam(population = adsl, observation = adae) |>
    define_plan(plan(
      analysis = "ae_summary",
      population = "apat",
      observation = "wk12",
      parameter = "inj;noninj;inj0rel;noninj0rel"
    )) |>
    define_population(name = "apat", group = "TRT01A", subset = SAFFL == "Y") |>
    define_observation(name = "wk12", group = "TRTA", subset = NULL, label = "Weeks 0 to 12") |>
    meta_build()

  expect_equal(collect_observation_index(meta, "apat", "wk12", "noninj"), c(3L, 4L, 5L))
  expect_equal(collect_observation_index(meta, "apat", "wk12", "noninj0rel"), c(3L, 4L))
})

test_that("all relatedness default parameters use consistent AREL coding", {
  rel_params <- c(
    "rel", "g340rel", "g350rel", "ser0rel", "dtc0rel",
    "disc0drel", "disc0ser0rel", "inj0rel", "noninj0rel"
  )

  adsl <- data.frame(
    USUBJID = c("01", "02"),
    TRT01A = factor(c("A", "B"), levels = c("A", "B")),
    SAFFL = c("Y", "Y")
  )
  adae <- data.frame(
    USUBJID = c("01", "01", "02", "02"),
    TRTA = factor(c("A", "A", "B", "B"), levels = c("A", "B")),
    AEDECOD = c("AE1", "AE2", "AE3", "AE4"),
    AEBODSYS = rep("SOC1", 4),
    ATOXGRN = c(3, 3, 3, 3),
    AESER = c("Y", "Y", "Y", "Y"),
    AESDTH = c("Y", "Y", "Y", "Y"),
    AEACN = rep("DRUG WITHDRAWN", 4),
    AECAT = c("I", "I", "OTHER", "OTHER"),
    AREL = c("Y", "N", "Y", "N")
  )

  meta <- meta_adam(population = adsl, observation = adae) |>
    define_plan(plan(
      analysis = "ae_summary",
      population = "apat",
      observation = "wk12",
      parameter = paste(rel_params, collapse = ";")
    )) |>
    define_population(name = "apat", group = "TRT01A", subset = SAFFL == "Y") |>
    define_observation(name = "wk12", group = "TRTA", subset = NULL, label = "Weeks 0 to 12") |>
    meta_build()

  expect_equal(collect_observation_index(meta, "apat", "wk12", "rel"), c(1L, 3L))
  expect_equal(collect_observation_index(meta, "apat", "wk12", "inj0rel"), 1L)
  expect_equal(collect_observation_index(meta, "apat", "wk12", "noninj0rel"), 3L)

  for (param in setdiff(rel_params, c("rel", "inj0rel", "noninj0rel"))) {
    expect_equal(
      collect_observation_index(meta, "apat", "wk12", param),
      c(1L, 3L),
      info = param
    )
  }
})
