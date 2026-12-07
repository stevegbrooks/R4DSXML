getDescription <- function(Nodeset, namespaces) {
    getVal(Nodeset, "./ns:Description/ns:TranslatedText[1]", namespaces)
}
