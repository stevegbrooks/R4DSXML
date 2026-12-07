getDLMD <- function(filepath) {
    doc <- xmlTreeParse(filepath, useInternalNodes = TRUE)
    ns <- namespaces(doc)
    groups <- getNodeSet(doc, "//ns:ItemGroupDef", ns)
    class_path <- if (ns[["def"]] == "http://www.cdisc.org/ns/def/v2.0") "@def:Class" else "./def:Class/@Name"
    data.frame(
        IGD_OID = getAttr(groups, "OID"),
        IGD_Domain = getAttr(groups, "Domain"),
        IGD_Name = getAttr(groups, "Name"),
        IGD_Repeating = getAttr(groups, "Repeating"),
        IGD_IsReferenceData = getAttr(groups, "IsReferenceData"),
        IGD_SASDatasetName = getAttr(groups, "SASDatasetName"),
        IGD_Purpose = getAttr(groups, "Purpose"),
        IGD_Structure = getVal(groups, "@def:Structure", ns),
        IGD_Class = getVal(groups, class_path, ns),
        IGD_ArchiveLocationID = getVal(groups, "@def:ArchiveLocationID", ns),
        IGD_Description = getDescription(groups, ns),
        IGD_title = getVal(groups, "./def:leaf/def:title", ns),
        stringsAsFactors = FALSE
    )
}
