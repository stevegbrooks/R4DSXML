getStudyMD <- function(filepath) {
    doc <- xmlTreeParse(filepath, useInternalNodes = TRUE)
    ns <- namespaces(doc)
    study <- getNodeSet(doc, "/ns:ODM/ns:Study[1]", ns)
    metadata <- getNodeSet(study[[1L]], "./ns:MetaDataVersion[1]", ns)
    if (ns[["def"]] == "http://www.cdisc.org/ns/def/v2.0") {
        name <- getVal(metadata, "@def:StandardName", ns)
        version <- getVal(metadata, "@def:StandardVersion", ns)
    } else {
        guides <- getNodeSet(metadata[[1L]], "./def:Standards/def:Standard[@Type='IG']", ns)
        name <- if (length(guides)) paste(getAttr(guides, "Name"), collapse = "; ") else NA_character_
        version <- if (length(guides)) paste(getAttr(guides, "Version"), collapse = "; ") else NA_character_
    }
    c(StudyName = getVal(study, "./ns:GlobalVariables/ns:StudyName", ns),
      StudyDescription = getVal(study, "./ns:GlobalVariables/ns:StudyDescription", ns),
      ProtocolName = getVal(study, "./ns:GlobalVariables/ns:ProtocolName", ns),
      DefineVersion = getVal(metadata, "@def:DefineVersion", ns),
      StandardName = name, StandardVersion = version)
}
