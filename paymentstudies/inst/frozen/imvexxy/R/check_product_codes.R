# A second look at what a payment was about. Each of its five product fields can hold a
# name and a national drug code (NDC). The study counts names. These tables show how often
# the two agree, and which payments hold the drug's code under another name. Medicare's
# file of claims by drug names brands and generics only, so it has no code to compare.

# SQL that is true when a code belongs to one of the products. A code is written as
# 50261-104-08, 50261-0104-08, 5026110408 or 50261010408, and leading zeros of either
# part may be missing.
#' @importFrom purrr map_chr
#' @noRd
is_product_code <- function(column, ndc_codes) {
  parts <- strsplit(ndc_codes, "-", fixed = TRUE)
  patterns <- purrr::map_chr(parts, \(part) {
    labeler <- sub("^0+", "", part[1])
    product <- sub("^0+", "", part[2])
    paste0("0*", labeler, "(-0*", product, "(-.*)?|0{0,", 4 - nchar(product), "}",
           product, "[0-9]{2})")
  })
  sprintf("COALESCE(regexp_full_match(trim(%s), '%s'), false)", column,
          paste(patterns, collapse = "|"))
}

# One row for each payment to a study OBGYN that holds the drug by name or by code, from
# the files as they are, or NULL without codes. Fields are paired by their number.
#' @importFrom DBI dbExecute dbGetQuery
#' @importFrom purrr pmap_chr
#' @noRd
mark_product_codes <- function(connection, payment_tables, drug, settings) {
  usable <- payment_tables[lengths(payment_tables$code_columns) > 0 &
                             !is.na(payment_tables$npi_column) &
                             payment_tables$program_year %in% settings$data_years, ]
  if (length(drug$ndc_codes) == 0 || nrow(usable) == 0) return(NULL)
  field_number <- \(columns) sub(".*([1-5])$", "\\1", columns)
  text_of <- \(column) if (is.na(column)) "CAST(NULL AS VARCHAR)" else
    sprintf("NULLIF(lower(trim(CAST(\"%s\" AS VARCHAR))), '')", column)
  selects <- purrr::pmap_chr(usable, \(program_year, table_name, npi_column, code_columns,
                                       product_columns, ...) {
    paste(vapply(as.character(1:5), \(field) {
      name_column <- product_columns[match(field, field_number(product_columns))]
      code_column <- code_columns[match(field, field_number(code_columns))]
      if (is.na(name_column) && is.na(code_column)) return("")
      sprintf(paste(
        "SELECT %d AS year, rowid AS payment_row, trim(CAST(\"%s\" AS VARCHAR)) AS NPI,",
        "%s AS name, %s AS code FROM payments.\"%s\""), as.integer(program_year),
        npi_column, text_of(name_column), text_of(code_column), table_name)
    }, "") |> (\(fields) fields[nzchar(fields)])(), collapse = " UNION ALL ")
  })
  DBI::dbExecute(connection, paste(
    "CREATE OR REPLACE TEMP TABLE product_fields AS SELECT fields.*,",
    "COALESCE(payment_names.is_drug, false) AS named,",
    is_product_code("code", drug$ndc_codes), "AS coded FROM (",
    paste(selects, collapse = " UNION ALL "), ") AS fields JOIN study_doctors USING (NPI)",
    "LEFT JOIN payment_names ON fields.name = payment_names.product_name",
    "WHERE name IS NOT NULL OR code IS NOT NULL"))
  tibble::as_tibble(DBI::dbGetQuery(connection, paste(
    "SELECT year, payment_row, NPI AS npi, bool_or(named) AS named,",
    "bool_or(coded) AS coded,",
    "bool_or(named AND code IS NOT NULL AND NOT coded) AS another_code,",
    "bool_and(named OR name IS NULL) AS no_other_name,",
    "bool_and(named OR coded) AS nothing_else,",
    "string_agg(name, ' + ' ORDER BY name) FILTER (coded AND NOT named)",
    "AS name_beside_code FROM product_fields GROUP BY 1, 2, 3",
    "HAVING bool_or(named) OR bool_or(coded)")))
}

# The first four rows of a year add up to its payments with the drug's name or code.
#' @importFrom dplyr mutate n n_distinct summarise
#' @importFrom purrr imap list_rbind
#' @noRd
count_product_codes <- function(coded) {
  groups <- list(
    "Name and code agree" = coded$named & coded$coded,
    "Name only, no code for it" = coded$named & !coded$coded & !coded$another_code,
    "Name only, with another product's code" = coded$named & !coded$coded &
      coded$another_code,
    "Code only, under another name or none" = coded$coded & !coded$named,
    "Of those with the name: nothing else named" = coded$named & coded$no_other_name,
    "Of all of them: nothing else named or coded" = coded$nothing_else)
  counts <- purrr::imap(groups, \(kept, title) {
    rows <- coded[kept, ]
    rbind(rows, dplyr::mutate(rows, year = 0)) |>
      dplyr::summarise(doctors = dplyr::n_distinct(.data$npi), payments = dplyr::n(),
                       .by = "year") |>
      dplyr::mutate(payment = title, .before = 1)
  }) |>
    purrr::list_rbind() |>
    dplyr::arrange(match(.data$payment, names(groups)), .data$year == 0, .data$year)
  shown <- hide_with_payments(counts)
  totals <- hide_total_of_one(ifelse(is.na(shown$payments), "hidden",
                                     as.character(shown$payments)), shown$payment,
                              shown$year == 0)
  shown$payments <- drop(totals)
  shown$year <- ifelse(shown$year == 0, "all years", as.character(shown$year))
  shown
}

# What a payment with the drug's code calls it, when that isn't the drug's name.
#' @importFrom dplyr filter n n_distinct summarise
#' @noRd
list_names_beside_code <- function(coded, how_many = 20) {
  coded |>
    dplyr::filter(.data$coded, !.data$named) |>
    dplyr::summarise(doctors = dplyr::n_distinct(.data$npi), payments = dplyr::n(),
                     .by = "name_beside_code") |>
    dplyr::filter(.data$doctors > 10) |>
    dplyr::arrange(dplyr::desc(.data$payments)) |>
    dplyr::transmute(name_on_the_payment = dplyr::coalesce(.data$name_beside_code,
                                                           "no name"),
                     .data$doctors, .data$payments) |>
    utils::head(how_many)
}

#' @importFrom tibble tibble
#' @noRd
check_product_codes <- function(coded, drug) {
  if (length(drug$ndc_codes) == 0) return(NULL)
  limit <- validity_limits()$code_only
  share <- if (is.null(coded) || nrow(coded) == 0) NA_real_ else
    mean(coded$coded & !coded$named)
  tibble::tibble(check = "Payments with the drug's product code but not its name",
                 measured = round(share, 4), expected = paste("at most", limit),
                 finding = if (is.na(share)) "not in the files" else
                   if (share > limit) "look closer" else "as expected")
}
