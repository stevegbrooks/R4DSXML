read_xml_document <- function(filepath) {
    # Expanding XInclude would let an upload read resources outside the submitted file.
    xmlTreeParse(filepath, useInternalNodes = TRUE, xinclude = FALSE)
}
