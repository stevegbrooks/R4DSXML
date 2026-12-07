getAttr <- function(Nodeset, Attr) {
    vapply(Nodeset, xmlGetAttr, character(1), name = Attr, default = NA_character_, USE.NAMES = FALSE)
}
