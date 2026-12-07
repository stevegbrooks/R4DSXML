getVal <- function(Nodeset, xpath, namespaces) {
    values <- vapply(Nodeset, function(node) {
        xpathSApply(node, paste0("string(", xpath, ")"), namespaces = namespaces)
    }, character(1), USE.NAMES = FALSE)
    values[values == ""] <- NA_character_
    values
}
