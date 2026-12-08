quote_check_values <- function(values) {
    paste0("'", gsub("'", "''", values, fixed = TRUE), "'")
}

read_where_clauses <- function(nodes, ns) {
    operators <- c(EQ = "=", NE = "!=", LT = "<", LE = "<=", GT = ">", GE = ">=",
                   IN = "IN", NOTIN = "NOT IN")
    doc <- if (length(nodes)) methods::as(nodes[[1L]], "XMLInternalDocument")
    clauses <- lapply(nodes, function(node) {
        checks <- getNodeSet(doc, "./ns:RangeCheck", ns, .node = node)
        if (!length(checks)) stop("Where clause has no range checks: ", xmlGetAttr(node, "OID"))
        lapply(checks, function(check) {
            item <- getVal(list(check), "@def:ItemOID", ns, doc)
            comparator <- getAttr(list(check), "Comparator")
            if (is.na(comparator)) comparator <- ""
            values <- vapply(getNodeSet(doc, "./ns:CheckValue", ns, .node = check), xmlValue, character(1))
            if (length(values)) {
                if (!comparator %in% names(operators)) {
                    stop("Unknown range comparator: ", comparator, " in ", xmlGetAttr(node, "OID"))
                }
                if (is.na(item)) stop("Range check has no ItemOID in ", xmlGetAttr(node, "OID"))
                is_list <- comparator %in% c("IN", "NOTIN")
                if (is_list) values <- sort(values, method = "radix")
                rendered <- paste(quote_check_values(values), collapse = ", ")
                if (is_list || length(values) > 1L) rendered <- paste0("(", rendered, ")")
                expression <- paste(operators[[comparator]], rendered)
            } else {
                formal <- getNodeSet(doc, "./ns:FormalExpression", ns, .node = check)
                if (!length(formal)) stop("Range check has no value or expression in ", xmlGetAttr(node, "OID"))
                expressions <- vapply(formal, xmlValue, character(1))
                expression <- paste(sprintf("FORMAL(%s, %s)", quote_check_values(getAttr(formal, "Context")),
                                            quote_check_values(expressions)), collapse = " / ")
            }
            list(item = item, expression = expression,
                 included = if (comparator %in% c("EQ", "IN")) values else character())
        })
    })
    stats::setNames(clauses, getAttr(nodes, "OID"))
}

format_where_condition <- function(alternatives, dataset, item_names, owners) {
    format_check <- function(check) {
        if (is.na(check$item)) return(check$expression)
        name <- unname(item_names[check$item])
        if (is.na(name)) stop("Undefined range-check ItemOID: ", check$item)
        domains <- owners[[check$item]]
        # Foreign keys need their dataset to distinguish equally named variables.
        if (length(domains) && !dataset %in% domains) {
            name <- if (length(domains) == 1L) paste(domains, name, sep = ".") else check$item
        }
        paste(name, check$expression)
    }
    clauses <- vapply(alternatives, function(checks) {
        terms <- vapply(checks, format_check, character(1))
        paste(sort(terms, method = "radix"), collapse = " AND ")
    }, character(1), USE.NAMES = FALSE)
    if (length(clauses) == 1L) return(clauses)
    paste0("(", sort(clauses, method = "radix"), ")", collapse = " OR ")
}

qualifier_rows <- function(parent, conditions, qnam_oid, labels) {
    permitted <- unlist(lapply(conditions, function(alternatives) {
        checks <- unlist(alternatives, recursive = FALSE, use.names = FALSE)
        qnam_checks <- Filter(function(check) identical(check$item, qnam_oid), checks)
        values <- unlist(lapply(qnam_checks, "[[", "included"), use.names = FALSE)
        intersect(values, names(labels))
    }), use.names = FALSE)
    if (!length(permitted)) return(NULL)

    rows <- parent[rep(1L, length(permitted)), , drop = FALSE]
    rows[setdiff(names(rows), "IGD_Name")] <- NA
    rows$ID_Name <- "QNAM/QLABEL Value List"
    rows$Permitted_Value <- permitted
    rows$Display_Value <- unname(labels[permitted])
    rows
}

conditional_item_refs <- function(value_list, clauses, ns) {
    doc <- methods::as(value_list, "XMLInternalDocument")
    refs <- getNodeSet(doc, "./ns:ItemRef", ns, .node = value_list)
    conditions <- lapply(refs, function(ref) {
        oids <- getAttr(getNodeSet(doc, "./def:WhereClauseRef", ns, .node = ref), "WhereClauseOID")
        missing <- setdiff(oids, names(clauses))
        if (length(missing)) stop("Undefined WhereClauseOID: ", missing[1L])
        clauses[oids]
    })
    # An unconditional value contributes no row to the Where Conditions report.
    keep <- lengths(conditions) > 0L
    list(refs = refs[keep], conditions = conditions[keep])
}

add_value_list_rows <- function(variables, items, lists, clauses, methods, code_lists, ns) {
    parents <- which(!is.na(variables$ID_ValueListOID))
    if (!length(parents)) return(variables)

    item_index <- stats::setNames(seq_len(nrow(items)), items$ID_OID)
    item_names <- stats::setNames(items$ID_Name, items$ID_OID)
    owners <- lapply(split(variables$IGD_Name, variables$IR_ItemOID), unique)
    qnam <- variables[variables$ID_Name == "QNAM", , drop = FALSE]
    qlabel_datasets <- variables$IGD_Name[variables$ID_Name == "QLABEL"]
    terms <- vapply(code_lists, function(cl) cl$text, character(1))

    extra <- lapply(parents, function(i) {
        parent <- variables[i, , drop = FALSE]
        list_oid <- parent$ID_ValueListOID
        if (!list_oid %in% names(lists)) stop("Undefined ValueListOID: ", list_oid)
        entries <- conditional_item_refs(lists[[list_oid]], clauses, ns)
        refs <- entries$refs
        if (!length(refs)) return(NULL)

        oids <- getAttr(refs, "ItemOID")
        indices <- unname(item_index[oids])
        missing <- oids[is.na(indices)]
        if (length(missing)) stop("Undefined value-level ItemOID: ", missing[1L], " in ", list_oid)
        values <- items[indices, , drop = FALSE]
        rows <- parent[rep(1L, length(refs)), , drop = FALSE]
        rows$IR_Mandatory <- getAttr(refs, "Mandatory")
        rows$IR_MethodOID <- getAttr(refs, "MethodOID")
        rows$ID_OriginType <- values$ID_OriginType
        rows$ID_OriginDescription <- values$ID_OriginDescription
        has_method <- !is.na(rows$IR_MethodOID)
        rows$ID_OriginDescription[has_method] <- unname(methods[rows$IR_MethodOID[has_method]])
        rows$Where_Condition <- vapply(entries$conditions, format_where_condition, character(1),
                                       dataset = parent$IGD_Name, item_names = item_names,
                                       owners = owners, USE.NAMES = FALSE)

        if (parent$ID_Name == "QVAL" || identical(parent$ID_Label, "Data Value")) {
            rows$Controlled_Terms <- unname(terms[values$ID_CodeListOID])
        }
        if (parent$ID_Name == "QVAL" && startsWith(parent$IGD_Name, "SUPP") &&
            parent$IGD_Name %in% qlabel_datasets) {
            j <- match(parent$IGD_Name, qnam$IGD_Name)
            if (!is.na(j) && qnam$ID_CodeListOID[j] %in% names(code_lists)) {
                labels <- code_lists[[qnam$ID_CodeListOID[j]]]$labels
                rows <- rbind(rows, qualifier_rows(parent, entries$conditions, qnam$IR_ItemOID[j], labels))
            }
        }
        rows
    })
    rbind(variables, do.call(rbind, extra))
}
