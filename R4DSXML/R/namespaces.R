namespaces <- function(doc) {
    odm <- c(ns = "http://www.cdisc.org/ns/odm/v1.3")
    metadata <- getNodeSet(doc, "/ns:ODM/ns:Study/ns:MetaDataVersion", odm)
    if (!length(metadata)) stop("Expected an ODM Study with a MetaDataVersion.")

    declared <- xmlNamespaceDefinitions(xmlRoot(doc), simplify = TRUE)
    uri <- xpathSApply(metadata[[1L]], "namespace-uri(@*[local-name()='DefineVersion'])")
    if (!nzchar(uri)) {
        candidates <- unique(unname(declared[startsWith(as.character(declared), "http://www.cdisc.org/ns/def/")]))
        if (length(candidates) != 1L) stop("Expected a Define-XML v2.0 or v2.1 namespace.")
        uri <- candidates[[1L]]
    }
    if (!uri %in% c("http://www.cdisc.org/ns/def/v2.0", "http://www.cdisc.org/ns/def/v2.1")) {
        stop("Unsupported Define-XML namespace: ", uri, ". Supported versions are v2.0 and v2.1.")
    }
    others <- declared[nzchar(names(declared)) & !names(declared) %in% c("ns", "def")]
    c(odm, def = unname(uri), others)
}
