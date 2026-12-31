# Decides, for every product name in the files, whether it is the chosen drug, in its
# class, the related drug or the control drug, and says why a near match was left
# out. The names are few, so they are sorted here and not in SQL, and the answer goes
# back to the database as a lookup table.
#
# Differs from the mirabegron code, where the longest listed name won. That works when
# every spelling of the drug is listed, but would file the brand Estrace under its
# generic estradiol, the longer word. Here the chosen drug wins, except where one of
# its names is only the beginning or a part of another listed name (Detrol, Detrol LA).
#' @importFrom dplyr mutate
#' @importFrom purrr map map_lgl
#' @importFrom stringr fixed str_detect str_escape str_remove str_squish str_to_lower
#' @noRd
sort_drug_names <- function(names_found, drug, source) {
  assertthat::assert_that(is.data.frame(names_found), source %in% c("payments", "claims"))
  tidy <- \(values) dplyr::coalesce(
    stringr::str_squish(stringr::str_to_lower(as.character(values))), "")
  product <- tidy(names_found$product_name)
  generic <- tidy(names_found$generic_name)
  both <- paste(product, generic, sep = " | ")
  finds <- \(listed_name) stringr::str_detect(both, name_pattern(listed_name,
                                                                 drug$match_names))
  own_names <- c(drug$brand_names, drug$generic_names)
  found_by <- purrr::map(stats::setNames(own_names, own_names), \(own_name) {
    longer <- drug$class_drugs[stringr::str_detect(drug$class_drugs,
                                                   stringr::fixed(own_name))]
    taken <- Reduce(`|`, purrr::map(longer, finds), rep(FALSE, length(both)))
    finds(own_name) & !taken
  })
  any_of_them <- \(listed_names) Reduce(`|`, found_by[listed_names],
                                        rep(FALSE, length(both)))
  matched <- any_of_them(own_names)
  # Only a generic name can bring in a combination. A listed brand always counts.
  combination <- !drug$count_combinations & matched & !any_of_them(drug$brand_names) &
    names_another_drug(product, generic, drug$generic_names)
  left_out <- Reduce(`|`, purrr::map(drug$leave_out_names, finds),
                     rep(FALSE, length(both)))
  wrong_form <- source == "payments" & lacks_words(both, found_by, drug$payment_must_say)
  is_drug <- matched & !combination & !left_out & !wrong_form
  in_class_list <- Reduce(`|`, purrr::map(drug$class_drugs, finds),
                          rep(FALSE, length(both)))
  same_generic <- !matched & nzchar(generic) & generic %in% generic[is_drug]
  listed <- \(listed_names) Reduce(`|`, purrr::map(listed_names, \(listed_name)
    stringr::str_detect(both, stringr::fixed(listed_name))), rep(FALSE, length(both)))
  dplyr::mutate(names_found,
    is_drug = is_drug, is_class = in_class_list | (is_drug & drug$drug_in_class),
    is_related = listed(drug$related_drug$names) & !is_drug,
    is_control = listed(drug$control_drug$names),
    status = dplyr::case_when(
      is_drug ~ "counted as the drug",
      matched & left_out ~ "left out: on your leave_out_names list",
      matched & combination ~ "left out: a combination product",
      matched & wrong_form ~ "left out: doesn't say what payment_must_say asks for",
      same_generic ~ "not counted: same generic name, but not one of your names",
      .data$is_class ~ "in the class", .default = "other"))
}

# A listed name counts when no letter touches it, so ella isn't found in stella but
# is in ella 30mg and ella30.
#' @noRd
name_pattern <- function(listed_name, match_names) {
  if (match_names == "anywhere") return(stringr::fixed(listed_name))
  stringr::regex(paste0("(?<![a-z])", stringr::str_escape(listed_name), "(?![a-z])"))
}

# TRUE when the name still holds a sign of a second drug once the listed generic is
# taken out. A hyphen and four letters at the end is a biosimilar's suffix.
#' @noRd
names_another_drug <- function(product, generic, generic_names) {
  second_drug <- "[/+&]| and | with |-(?![a-z]{4}$)"
  purrr::map2_lgl(product, generic, \(one_product, one_generic) {
    name <- if (nzchar(one_generic)) one_generic else one_product
    held <- generic_names[stringr::str_detect(name, stringr::fixed(generic_names))]
    if (length(held) == 0) return(FALSE)
    longest <- held[which.max(nchar(held))]
    stringr::str_detect(stringr::str_remove(name, stringr::fixed(longest)), second_drug)
  })
}

# Payments that match only names whose rule asks for words they don't hold.
#' @noRd
lacks_words <- function(both, found_by, payment_must_say) {
  if (length(payment_must_say) == 0) return(rep(FALSE, length(both)))
  passes <- purrr::imap(found_by, \(found, own_name) {
    if (!own_name %in% names(payment_must_say)) return(found)
    found & stringr::str_detect(both, payment_must_say[[own_name]])
  })
  !Reduce(`|`, passes)
}

# The names in the files closest to one that wasn't found, for the error message.
#' @noRd
suggest_names <- function(wanted_name, names_in_files, how_many = 5) {
  names_in_files <- unique(names_in_files[!is.na(names_in_files) & nzchar(names_in_files)])
  if (length(names_in_files) == 0) return(character())
  letters_apart <- drop(utils::adist(wanted_name, names_in_files, ignore.case = TRUE))
  names_in_files[order(letters_apart)][seq_len(min(how_many, length(names_in_files)))]
}
