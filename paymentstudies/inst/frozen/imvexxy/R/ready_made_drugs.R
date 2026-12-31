#' The drugs the mirabegron study has already defined
#'
#' Returns a drug with the names, class and years written down in the study's plan
#' of December 25, 2026 and its Addendum 4 of December 28, 2026: mirabegron, and the
#' plan's five other drugs. Any other drug goes through choose_drug().
#'
#' For the other five, the plan studies the same doctors as for mirabegron, OBGYNs
#' who prescribed a bladder drug. For ospemifene, prasterone and the vaginal
#' estrogens a study of its own would more naturally start from another group, so
#' think about choose_drug() for those.
#'
#' @param drug_name Character. "mirabegron", "solifenacin", "vibegron",
#'   "ospemifene", "prasterone" or "vaginal estrogens".
#' @param last_year Number. The last year of files to use. Only vibegron's years
#'   grow with it, as the plan says.
#' @param protocol Character. "mirabegron plan" keeps the locked rules. "common" follows
#'   the frozen protocol for new studies, as choose_drug() does.
#' @param verbose Logical. TRUE logs the choices.
#'
#' @return A list of class "study_drug", as from choose_drug().
#'
#' @importFrom assertthat assert_that is.string
#' @export
#'
#' @examples
#' # 1. The study as it stands.
#' mirabegron <- ready_made_drug(drug_name = "mirabegron", last_year = 2022,
#'                               protocol = "mirabegron plan", verbose = TRUE)
#' #> [drug_study] First payments counted: 2015 to 2021
#'
#' # 2. Gemtesa with the 2023 and 2024 Medicare files.
#' vibegron <- ready_made_drug(drug_name = "vibegron", last_year = 2024,
#'                             protocol = "common", verbose = FALSE)
#' vibegron$payment_years
#' #> [1] 2021 2022 2023
#'
#' # 3. Osphena, which Medicare covered from May 2018.
#' ospemifene <- ready_made_drug(drug_name = "ospemifene", last_year = 2022,
#'                               protocol = "common", verbose = FALSE)
#' ospemifene$trend_years
#' #> [1] 2020 2021
ready_made_drug <- function(drug_name = "mirabegron", last_year = 2022,
                            protocol = "mirabegron plan", verbose = TRUE) {
  definitions <- planned_definitions()
  assertthat::assert_that(assertthat::is.string(drug_name),
    drug_name %in% names(definitions), msg = paste0(
      "No ready-made drug by that name. There are: ",
      paste(names(definitions), collapse = ", "),
      ". Use choose_drug() for any other one"))
  definition <- definitions[[drug_name]]
  shared <- list(class_label = "bladder drug", class_drugs = bladder_drug_names(),
                 last_year = last_year, match_names = "anywhere",
                 count_combinations = TRUE, protocol = protocol, verbose = verbose)
  do.call(choose_drug, utils::modifyList(shared, definition, keep.null = TRUE))
}

#' @noRd
planned_definitions <- function() {
  myrbetriq <- c(Myrbetriq = "myrbetriq", Myrbetriq = "mirabegron")
  vesicare <- c(Vesicare = "vesicare", Vesicare = "solifenacin")
  from_plan <- "Defined in the mirabegron study's plan and its Addendum 4"
  vaginal <- c("estrace", "estring", "vagifem", "yuvafem", "imvexxy", "premarin")
  list(
    mirabegron = list(
      drug_name = "Myrbetriq", brand_names = "myrbetriq", generic_names = "mirabegron",
      sold_from = 2012, generic_from = 2024, payment_years = 2015:2021,
      related_drug = vesicare,
      reason = "The study's own drug, as locked on December 25, 2026"),
    solifenacin = list(
      drug_name = "Vesicare", brand_names = "vesicare", generic_names = "solifenacin",
      sold_from = 2005, generic_from = 2019, payment_years = 2015:2017,
      related_drug = myrbetriq, reason = from_plan),
    vibegron = list(
      drug_name = "Gemtesa", brand_names = "gemtesa", generic_names = "vibegron",
      sold_from = 2021, related_drug = myrbetriq, reason = from_plan),
    ospemifene = list(
      drug_name = "Osphena", brand_names = "osphena", generic_names = "ospemifene",
      sold_from = 2013, covered_from = 2018, payment_years = 2019:2021,
      drug_in_class = FALSE, related_drug = NULL, reason = from_plan),
    prasterone = list(
      drug_name = "Intrarosa", brand_names = "intrarosa", generic_names = "prasterone",
      sold_from = 2017, covered_from = 2018, payment_years = 2019:2021,
      drug_in_class = FALSE, related_drug = NULL, reason = from_plan),
    "vaginal estrogens" = list(
      drug_name = "Vaginal estrogens", brand_names = vaginal, generic_names = NULL,
      sold_from = 1978, payment_years = 2015:2021, drug_in_class = FALSE,
      payment_must_say = c(premarin = "vag|cream"), related_drug = NULL,
      reason = from_plan))
}

#' Names of the bladder drugs in the mirabegron study
#'
#' The study's drug list, from mufflyt/coi with the additions of December 25, 2026.
#'
#' @return Character. Brand and generic names in lower case.
#' @export
#' @examples
#' utils::head(bladder_drug_names(), 3)
#' #> [1] "detrol"      "tolterodine" "detrol la"
bladder_drug_names <- function() {
  c("detrol", "tolterodine", "detrol la", "ditropan", "ditropan xl", "oxybutynin",
    "oxybutynin chloride", "oxybutynin chloride er", "enablex", "darifenacin",
    "gelnique", "oxytrol", "sanctura", "sanctura xr", "trospium", "toviaz",
    "fesoterodine", "vesicare", "solifenacin", "myrbetriq", "mirabegron", "gemtesa",
    "vibegron")
}
