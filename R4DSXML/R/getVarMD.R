processCodeLists <- function(doc, ns) {
    lists <- getNodeSet(doc, "//ns:CodeList", ns)
    result <- lapply(lists, function(node) {
        items <- getNodeSet(node, "./ns:CodeListItem | ./ns:EnumeratedItem", ns)
        codes <- getAttr(items, "CodedValue")
        labels <- getVal(items, "./ns:Decode/ns:TranslatedText[1]", ns)
        decoded <- vapply(items, xmlName, character(1)) == "CodeListItem"
        terms <- codes
        terms[decoded] <- sprintf('"%s" = "%s"', codes[decoded],
                                  ifelse(is.na(labels[decoded]), codes[decoded], labels[decoded]))
        list(text = paste0(xmlGetAttr(node, "Name"), "\n", paste(terms, collapse = "\n")),
             labels = stats::setNames(labels, codes))
    })
    stats::setNames(result, getAttr(lists, "OID"))
}

processItemRefs <- function(groups, ns) {
    refs <- lapply(groups, getNodeSet, path = "./ns:ItemRef", namespaces = ns)
    dataset <- rep(getAttr(groups, "Name"), lengths(refs))
    items <- do.call(c, unname(refs))
    data.frame(
        IGD_Name = dataset, IR_ItemOID = getAttr(items, "ItemOID"),
        IR_OrderNumber = as.integer(getAttr(items, "OrderNumber")),
        IR_Mandatory = getAttr(items, "Mandatory"),
        IR_KeySequence = as.integer(getAttr(items, "KeySequence")),
        IR_MethodOID = getAttr(items, "MethodOID"), stringsAsFactors = FALSE
    )
}

getVarMD <- function(filepath) {
    doc <- xmlTreeParse(filepath, useInternalNodes = TRUE)
    ns <- namespaces(doc)
    groups <- getNodeSet(doc, "//ns:ItemGroupDef", ns)
    refs <- processItemRefs(groups, ns)
    items <- getItemDef(doc, ns)
    variables <- merge(refs, items, by.x = "IR_ItemOID", by.y = "ID_OID")

    method_nodes <- getNodeSet(doc, "//ns:MethodDef", ns)
    methods <- stats::setNames(trimws(getDescription(method_nodes, ns)), getAttr(method_nodes, "OID"))
    if (length(methods)) {
        variables <- variables[c("IR_MethodOID", setdiff(names(variables), "IR_MethodOID"))]
        missing <- is.na(variables$ID_OriginDescription)
        variables$ID_OriginDescription[missing] <- unname(methods[variables$IR_MethodOID[missing]])
    }

    for (column in c("Controlled_Terms", "Display_Value", "Permitted_Value", "Where_Condition")) {
        variables[[column]] <- rep(NA_character_, nrow(variables))
    }
    list_nodes <- getNodeSet(doc, "//def:ValueListDef", ns)
    lists <- stats::setNames(list_nodes, getAttr(list_nodes, "OID"))
    clauses <- read_where_clauses(getNodeSet(doc, "//def:WhereClauseDef", ns), ns)
    variables <- add_value_list_rows(variables, items, lists, clauses, methods,
                                     processCodeLists(doc, ns), ns)
    variables <- variables[order(variables$IGD_Name, variables$IR_OrderNumber), , drop = FALSE]
    row.names(variables) <- NULL
    variables
}
