quote_check_values <- function(values) {
    paste0("'", gsub("'", "''", values, fixed = TRUE), "'")
}

read_where_clauses <- function(nodes, ns) {
    operators <- c(EQ = "=", NE = "!=", LT = "<", LE = "<=", GT = ">", GE = ">=",
                   IN = "IN", NOTIN = "NOT IN")
    clauses <- lapply(nodes, function(node) {
        checks <- getNodeSet(node, "./ns:RangeCheck", ns)
        if (!length(checks)) stop("Where clause has no range checks: ", xmlGetAttr(node, "OID"))
        lapply(checks, function(check) {
            item <- getVal(list(check), "@def:ItemOID", ns)
            comparator <- xmlGetAttr(check, "Comparator", default = "")
            values <- vapply(getNodeSet(check, "./ns:CheckValue", ns), xmlValue, character(1))
            if (length(values)) {
                if (!comparator %in% names(operators)) stop("Unknown range comparator: ", comparator)
                if (is.na(item)) stop("Range check has no ItemOID in ", xmlGetAttr(node, "OID"))
                is_list <- comparator %in% c("IN", "NOTIN")
                if (is_list) values <- sort(values, method = "radix")
                rendered <- paste(quote_check_values(values), collapse = ", ")
                if (is_list || length(values) > 1L) rendered <- paste0("(", rendered, ")")
                expression <- paste(operators[[comparator]], rendered)
            } else {
                formal <- getNodeSet(check, "./ns:FormalExpression", ns)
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

format_where_clause <- function(checks, dataset, item_names, owners) {
    terms <- vapply(checks, function(check) {
        if (is.na(check$item)) return(check$expression)
        name <- unname(item_names[check$item])
        if (is.na(name)) stop("Undefined range-check ItemOID: ", check$item)
        domains <- owners[[check$item]]
        # Foreign keys need their dataset to distinguish equally named variables.
        if (length(domains) && !dataset %in% domains) {
            name <- if (length(domains) == 1L) paste(domains, name, sep = ".") else check$item
        }
        paste(name, check$expression)
    }, character(1))
    paste(sort(terms, method = "radix"), collapse = " AND ")
}

qualifier_rows <- function(parent, conditions, qnam_oid, labels) {
    permitted <- unlist(lapply(conditions, function(alternatives) {
        values <- unlist(lapply(alternatives, function(checks) {
            unlist(lapply(checks, function(check) {
                if (identical(check$item, qnam_oid)) check$included
            }), use.names = FALSE)
        }), use.names = FALSE)
        unique(values[values %in% names(labels)])
    }), use.names = FALSE)
    if (!length(permitted)) return(NULL)

    rows <- parent[rep(1L, length(permitted)), , drop = FALSE]
    rows[setdiff(names(rows), "IGD_Name")] <- NA
    rows$ID_Name <- "QNAM/QLABEL Value List"
    rows$Permitted_Value <- permitted
    rows$Display_Value <- unname(labels[permitted])
    rows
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
        refs <- getNodeSet(lists[[list_oid]], "./ns:ItemRef", ns)
        alternatives <- lapply(refs, function(ref) {
            oids <- getAttr(getNodeSet(ref, "./def:WhereClauseRef", ns), "WhereClauseOID")
            missing <- setdiff(oids, names(clauses))
            if (length(missing)) stop("Undefined WhereClauseOID: ", missing[1])
            clauses[oids]
        })
        # An unconditional value contributes no row to the Where Conditions report.
        has_condition <- lengths(alternatives) > 0L
        if (!any(has_condition)) return(NULL)
        refs <- refs[has_condition]
        alternatives <- alternatives[has_condition]

        indices <- unname(item_index[getAttr(refs, "ItemOID")])
        if (anyNA(indices)) stop("Undefined value-level ItemOID in ", list_oid)
        values <- items[indices, , drop = FALSE]
        rows <- parent[rep(1L, length(refs)), , drop = FALSE]
        rows$IR_Mandatory <- getAttr(refs, "Mandatory")
        rows$IR_MethodOID <- getAttr(refs, "MethodOID")
        rows$ID_OriginType <- values$ID_OriginType
        rows$ID_OriginDescription <- values$ID_OriginDescription
        has_method <- !is.na(rows$IR_MethodOID)
        rows$ID_OriginDescription[has_method] <- unname(methods[rows$IR_MethodOID[has_method]])
        rows$Where_Condition <- vapply(alternatives, function(group) {
            texts <- vapply(group, format_where_clause, character(1), dataset = parent$IGD_Name,
                            item_names = item_names, owners = owners, USE.NAMES = FALSE)
            if (length(texts) == 1L) return(texts)
            paste0("(", sort(texts, method = "radix"), ")", collapse = " OR ")
        }, character(1), USE.NAMES = FALSE)

        if (parent$ID_Name == "QVAL" || identical(parent$ID_Label, "Data Value")) {
            rows$Controlled_Terms <- unname(terms[values$ID_CodeListOID])
        }
        if (parent$ID_Name == "QVAL" && startsWith(parent$IGD_Name, "SUPP") &&
            parent$IGD_Name %in% qlabel_datasets) {
            j <- match(parent$IGD_Name, qnam$IGD_Name)
            if (!is.na(j) && qnam$ID_CodeListOID[j] %in% names(code_lists)) {
                labels <- code_lists[[qnam$ID_CodeListOID[j]]]$labels
                rows <- rbind(rows, qualifier_rows(parent, alternatives, qnam$IR_ItemOID[j], labels))
            }
        }
        rows
    })
    rbind(variables, do.call(rbind, extra))
}
