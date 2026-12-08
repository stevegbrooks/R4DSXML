getVal <- function(Nodeset, xpath, namespaces, doc = methods::as(Nodeset[[1L]], "XMLInternalDocument")) {
    query <- paste0("string(", xpath, ")")
    # A node set belongs to one document. Reusing it avoids XML's per-node coercion.
    values <- vapply(Nodeset, function(node) {
        xpathApply(doc, query, namespaces = namespaces, .node = node)
    }, character(1), USE.NAMES = FALSE)
    values[values == ""] <- NA_character_
    values
}
