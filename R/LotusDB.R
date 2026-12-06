# URL <- "https://lotus.naturalproducts.net/api/search/simple?query=Vitis%20vinifera"
#
# knsckCompounds <- request(URL) |>
#   req_perform() |>
#   resp_body_json()
#
#
# lotusCompounds <- knsckCompounds |>
#   _$naturalProducts |>
#   purrr::map(~ purrr::keep(.x, ~ .x == "id"))
#
#
# eh <- do.call(rbind.data.frame, lotusCompounds)
#
# property <- "id"
#
# eh <- purrr::map_dfr(lotusCompounds, function(myBigList) {
#
#   tibble::tibble(!!property := unlist(myBigList[[property]][1])[1] %||% NA)
#
# })
#
#
# properties <- c("lotus_id", "traditional_name", "molecular_formula", "molecular_weight")
#
# finalCompoundList <- as.data.frame(do.call(cbind,
#                                            lapply(properties,
#                                                   function(prop) .getKeggProperties(lotusCompounds, prop)))) |>
#   na.omit() |>
#   mutate(exact_mass = MetaboCoreUtils::calculateMass(molecular_formula))

#' Extracts compounds from Lotus DB
#'
#' @param taxon Name of the taxon, e.g. "Vitis" or "Vitis vinifera".
#'   Case-insensitive.
#' @param rank Taxonomic rank of `taxon`: one of "genus" (default), "species"
#'   or "family".
#' @importFrom data.table as.data.table :=
#' @importFrom WikidataQueryServiceR query_wikidata
#' @importFrom MetaboCoreUtils calculateMass
#' @importFrom stats na.omit
.getLotusCompounds <- function(taxon, rank = c("genus", "species", "family")) {
  rank <- match.arg(rank)

  taxon <- paste0(toupper(substring(taxon, 1, 1)), tolower(substring(taxon, 2)))

  query <- .buildLotusQuery(taxon, rank)

  output <- as.data.table(query_wikidata(query))

  if (!nrow(output)) {
    warning("No compounds found for ", taxon, " (", rank, ")")
    return(output)
  }

  output[, formula := chartr(intToUtf8(0x2080:0x2089), "0123456789", formula)]
  output[, mono := MetaboCoreUtils::calculateMass(formula)]
  output <- na.omit(output)

  outputFinal <- output[, .(names = paste(sort(unique(na.omit(compoundLabel))), collapse = " | "),
                            taxa = paste(sort(unique(taxonName)), collapse = "; "),
                            ENTRY = NA,
                            CID = NA,
                            SNPSCKID = NA,
                            BRITE = NA,
                            pathways = NA),
                        by = .(formula, mono)]

  setnames(outputFinal, c("names", "taxa", "formula", "mono"), c("NAME", "ORGANISM", "FORMULA", "EXACT_MASS"))
  setcolorder(outputFinal, c("ENTRY", "NAME", "CID", "SNPSCKID", "FORMULA", "EXACT_MASS", "BRITE", "pathways", "ORGANISM"))


  return(outputFinal)
}


#' Helper function for .getLotusCompounds to specify query
#'
#' @param taxon Name of the taxon, e.g. "Vitis" or "Vitis vinifera".
#'   Case-insensitive.
#' @param rank Taxonomic rank of `taxon`: one of "genus" (default), "species"
#'   or "family".
.buildLotusQuery <- function(taxon, rank) {

  lotusLevels <- c(genus = "Q34740", species = "Q7432", family = "Q35409")

  paste0(
    'SELECT DISTINCT ?compound ?compoundLabel ?formula ?inchikey ?taxonName WHERE {
  ?alvo wdt:P225 "', taxon, '" ; wdt:P105 wd:', lotusLevels[[rank]], ' .
  ?taxon wdt:P171* ?alvo ; wdt:P225 ?taxonName .
  ?compound wdt:P703 ?taxon ; wdt:P274 ?formula .
  OPTIONAL { ?compound wdt:P235 ?inchikey . }
  SERVICE wikibase:label { bd:serviceParam wikibase:language "en". }
}')

}
