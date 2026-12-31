# The rules that end a study before its answer: overlap of the payments, contact with the
# company before, and size. Their limits were fixed before any Imvexxy count was read.
settings_for <- function(...) {
  drug <- choose_drug("Imvexxy", "imvexxy", NULL, sold_from = 2018,
    class_label = "vaginal estrogen", class_drugs = c("vagifem", "premarin"),
    baseline_years = 2016:2017, payment_years = 2018:2021,
    maker_names = c("therapeuticsmd", "mayne pharma"), verbose = FALSE)
  build_settings(drug, study_rules(verbose = FALSE, ...))
}

# n_paid newly paid and 3 * n_paid comparison doctors, all in 2019. share_after of
# each side has visible claims the year after, and nobody has any before.
make_stack <- function(n_paid = 1000, share_after = 0.2, n_unpaid = 3 * n_paid) {
  seen <- \(how_many) seq_len(how_many) <= round(share_after * how_many)
  tibble::tibble(npi = as.character(seq_len(n_paid + n_unpaid)), comparison_id = "2019",
                 paid = seq_len(n_paid + n_unpaid) <= n_paid, before = FALSE,
                 after = c(seen(n_paid), seen(n_unpaid)))
}
make_months <- function(stacked, share_alone = 1, share_same_company = 0) {
  paid <- stacked$npi[stacked$paid]
  part <- \(share) seq_along(paid) <= round(share * length(paid))
  dplyr::bind_rows(
    # The company paid someone outside the study in 2018, so it had begun to report.
    tibble::tibble(npi = "outside", payment_month = as.Date("2018-02-01"), n_drug = 0,
                   n_drug_alone = 0, n_same_maker = 1),
    tibble::tibble(npi = paid, payment_month = as.Date("2019-03-01"), n_drug = 1,
                   n_drug_alone = as.numeric(part(share_alone)), n_same_maker = 0),
    tibble::tibble(npi = paid[part(share_same_company)],
                   payment_month = as.Date("2018-05-01"), n_drug = 0, n_drug_alone = 0,
                   n_same_maker = 1))
}
judge <- function(stacked = make_stack(), ..., settings = settings_for()) {
  assess_go_or_stop(stacked, list(payment_months = make_months(stacked, ...)), settings)
}
finding <- function(judged, words) judged$finding[grepl(words, judged$rule)]

testthat::test_that("a large study with its own payments goes on", {
  judged <- judge()
  testthat::expect_equal(nrow(judged), 5)
  testthat::expect_equal(unique(judged$finding), "go")
})

testthat::test_that("hall of shame: Estring, 1.3% named alone, 59% paid by Pfizer before", {
  judged <- judge(share_alone = 0.013, share_same_company = 0.59)
  testthat::expect_equal(finding(judged, "alone"), "stop")
  testthat::expect_equal(finding(judged, "same company"), "stop")
  testthat::expect_equal(judged$measured[grepl("alone", judged$rule)], "0.013")
})

testthat::test_that("each limit falls where it was written down", {
  alone <- \(share) finding(judge(share_alone = share), "alone")
  testthat::expect_equal(purrr::map_chr(c(0.499, 0.5, 0.799, 0.8), alone),
                         c("stop", "look closer", "look closer", "go"))
  company <- \(share) finding(judge(share_same_company = share), "same company")
  testthat::expect_equal(purrr::map_chr(c(0.25, 0.251, 0.5, 0.501), company),
                         c("go", "look closer", "look closer", "stop"))
  paid <- \(n_paid) finding(judge(make_stack(n_paid, n_unpaid = 3000)), "Newly paid doctors kept")
  testthat::expect_equal(purrr::map_chr(c(199, 200), paid), c("stop", "go"))
  seen <- \(share) finding(judge(make_stack(1000, share)), "both sides")
  testthat::expect_equal(purrr::map_chr(c(0.024, 0.025), seen), c("stop", "go"))
})

testthat::test_that("the smallest difference is worked out by the written formula", {
  # 1,000 paid and 3,000 comparison doctors, 20% seen after and none before.
  by_hand <- (stats::qnorm(1 - 0.005 / 2) + stats::qnorm(0.8)) * 1.2 *
    sqrt(0.2 * (1 / 1000 + 1 / 3000))
  stacked <- make_stack()
  testthat::expect_equal(smallest_detectable(stacked, go_limits())$smallest, by_hand)
  testthat::expect_equal(smallest_detectable(stacked, go_limits())$share_after, 0.2)
  # Few prescribers and few paid doctors: only a change beyond a doubling would show.
  testthat::expect_equal(finding(judge(make_stack(300, 0.04, 6000)), "Smallest"), "stop")
})

testthat::test_that("years are weighed by their newly paid doctors", {
  first <- make_stack(100, 0.1)
  second <- make_stack(300, 0.3)
  second$comparison_id <- "2020"
  second$npi <- paste0("b", second$npi)
  testthat::expect_equal(smallest_detectable(rbind(first, second), go_limits())$share_after,
                         0.25)
})

testthat::test_that("hall of shame: later prescribing is one number for both sides", {
  # Paid doctors all prescribe later and no one else does, or the other way round. The
  # table must not tell these two worlds apart.
  stacked <- make_stack(1000, 0, 1000)
  other_way <- stacked
  stacked$after <- stacked$paid
  other_way$after <- !other_way$paid
  testthat::expect_equal(judge(stacked), judge(other_way))
  words <- unlist(judge(stacked))
  testthat::expect_false(any(grepl("(^| )(paid|comparison) doctors .*after", words)))
})

testthat::test_that("a group of 1 to 10 isn't shown, and still decides", {
  judged <- judge(share_alone = 0.005)
  testthat::expect_equal(judged$measured[grepl("alone", judged$rule)], "1 to 10 doctors")
  testthat::expect_equal(finding(judged, "alone"), "stop")
})

testthat::test_that("nobody paid, or no company named, is said and not guessed", {
  empty <- judge(make_stack(0, 0.2, 500))
  testthat::expect_equal(finding(empty, "Newly paid doctors kept"), "stop")
  testthat::expect_equal(finding(empty, "Smallest"), "stop")
  no_company <- settings_for()
  no_company$maker_names <- character()
  judged <- judge(settings = no_company)
  testthat::expect_equal(finding(judged, "same company"), "look closer")
  testthat::expect_equal(judged$measured[grepl("same company", judged$rule)], "not given")
})

testthat::test_that("a doctor counts as named alone only when every first payment is", {
  stacked <- make_stack()
  months <- make_months(stacked)
  months$n_drug <- 2
  judged <- assess_go_or_stop(stacked, list(payment_months = months), settings_for())
  testthat::expect_equal(finding(judged, "alone"), "stop")
})

testthat::test_that("a changed limit is named among the rules changed", {
  drug <- choose_drug("Imvexxy", "imvexxy", NULL, sold_from = 2018,
    class_label = "vaginal estrogen", class_drugs = "premarin", verbose = FALSE)
  rules <- study_rules()
  testthat::expect_equal(list_rule_changes(drug, rules), "none")
  rules$go_limits$alone_stop <- 0.01
  testthat::expect_match(list_rule_changes(drug, rules), "alone_stop = 0.01")
})

testthat::test_that("hall of shame: a company that didn't report yet can't look new", {
  # Nobody has any payment from the company in 2018, because it began to report in 2019.
  # Doctors first paid in 2019 say nothing about contact, so only 2020 is read.
  first <- make_stack(1000)
  second <- make_stack(1000)
  second$comparison_id <- "2020"
  second$npi <- paste0("b", second$npi)
  months <- dplyr::filter(make_months(first), .data$npi != "outside")
  later <- dplyr::filter(make_months(second), .data$npi != "outside")
  later$payment_month <- as.Date("2020-03-01")
  known <- tibble::tibble(npi = second$npi[1:600], payment_month = as.Date("2019-06-01"),
                          n_drug = 0, n_drug_alone = 0, n_same_maker = 1)
  judged <- assess_go_or_stop(rbind(first, second),
    list(payment_months = rbind(months, later, known)), settings_for())
  testthat::expect_equal(judged$measured[grepl("same company", judged$rule)], "0.6")
  testthat::expect_equal(finding(judged, "same company"), "stop")
  # With no readable year at all, that is said.
  only_first <- assess_go_or_stop(first, list(payment_months = months), settings_for())
  testthat::expect_equal(only_first$measured[grepl("same company", only_first$rule)],
                         "can't be read")
  testthat::expect_equal(finding(only_first, "same company"), "look closer")
})
