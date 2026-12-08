getAttr <- function(Nodeset, Attr) {
    prefixed <- grepl(":", Attr, fixed = TRUE)
    vapply(Nodeset, function(node) {
        # Namespace URLs add an S4 object to every lookup on a namespaced node.
        attrs <- xmlAttrs(node, addNamespacePrefix = prefixed, addNamespaceURLs = FALSE)
        index <- match(Attr, names(attrs))
        if (is.na(index)) NA_character_ else attrs[[index]]
    }, character(1), USE.NAMES = FALSE)
}
