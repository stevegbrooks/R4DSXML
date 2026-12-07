getValMD <- function(filepath) {
    doc <- read_xml_document(filepath)
    ns <- namespaces(doc)
    lists <- getNodeSet(doc, "//def:ValueListDef", ns)
    refs <- lapply(lists, getNodeSet, path = "./ns:ItemRef", namespaces = ns)
    list_ids <- rep(getAttr(lists, "OID"), lengths(refs))
    nodes <- do.call(c, unname(refs))
    values <- data.frame(
        ValueListOID = list_ids,
        IR_ItemOID = getAttr(nodes, "ItemOID"),
        IR_OrderNumber = as.integer(getAttr(nodes, "OrderNumber")),
        IR_Mandatory = getAttr(nodes, "Mandatory"),
        stringsAsFactors = FALSE
    )
    values <- merge(values, getItemDef(doc, ns), by.x = "IR_ItemOID", by.y = "ID_OID")
    values <- values[order(values$ValueListOID, values$IR_OrderNumber), , drop = FALSE]
    row.names(values) <- NULL
    values
}
