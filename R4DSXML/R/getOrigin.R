getOrigin <- function(Nodeset, namespaces) {
    origins <- lapply(Nodeset, getNodeSet, path = "./def:Origin", namespaces = namespaces)
    # Empty positions keep a description aligned with its type when an item has several origins.
    collapse <- function(values) {
        if (all(is.na(values))) return(NA_character_)
        values[is.na(values)] <- ""
        paste(values, collapse = "\n")
    }
    types <- vapply(origins, function(nodes) collapse(getAttr(nodes, "Type")), character(1))
    descriptions <- vapply(origins, function(nodes) {
        values <- getDescription(nodes, namespaces)
        values[!is.na(values) & !nzchar(trimws(values))] <- NA_character_
        collapse(values)
    }, character(1))
    list(unname(types), unname(descriptions))
}
