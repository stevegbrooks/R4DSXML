getItemDef <- function(doc, ns = namespaces(doc)) {
    items <- getNodeSet(doc, "//ns:ItemDef", ns)
    origin <- getOrigin(items, ns)
    result <- data.frame(
        ID_OID = getAttr(items, "OID"), ID_Name = getAttr(items, "Name"),
        ID_Length = as.integer(getAttr(items, "Length")),
        ID_SignificantDigits = as.integer(getAttr(items, "SignificantDigits")),
        ID_DataType = getAttr(items, "DataType"),
        ID_Label = getDescription(items, ns),
        ID_SASFieldName = getAttr(items, "SASFieldName"), stringsAsFactors = FALSE
    )
    if (ns[["def"]] == "http://www.cdisc.org/ns/def/v2.1") {
        result$ID_DisplayFormat <- getVal(items, "@def:DisplayFormat", ns)
    } else {
        result$ID_SASFormatName <- getAttr(items, "SASFormatName")
    }
    result$ID_CodeListOID <- getVal(items, "./ns:CodeListRef/@CodeListOID", ns)
    result$ID_OriginType <- origin[[1L]]
    result$ID_OriginDescription <- origin[[2L]]
    result$ID_ValueListOID <- getVal(items, "./def:ValueListRef/@ValueListOID", ns)
    result
}
