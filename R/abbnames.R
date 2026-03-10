#' Abbreviated species names
#'
#' Creates a vector of unique abbreviated names from full names of species
#' extracted from a community data frame.
#' Format: "Genus.species" -> "Gen.spe". 
#' Adapted from the function vegan::make.cepnames() of Jari Oksanen.
#' 
#' @author François Gillet, 2018-12-27
#' @param names a vector of species names
#' @return A character vector of unique abbreviated species names.
#' @export
#' @examples
#' data("Doubs")
#' fishtraits$LatinName
#' ana <- abbnames(fishtraits$LatinName)
#' cbind.data.frame(Acronym = names(spe), "Full name" = fishtraits$LatinName, 
#' "Abbreviated name" = ana)

abbnames <- function(names) {
    names <- make.names(names, unique = FALSE)
    names <- lapply(strsplit(names, "\\."), function(x) if (length(x) > 1)
        substring(x, 1, 3) else x)
    names <- unlist(lapply(names, function(x) if (length(x) > 1)
        paste(x[c(1, length(x))], collapse = ".") else x))
    names <- abbreviate(names, 7)
    names <- make.names(names, unique = TRUE)
    names
}
