read_where_clauses <- function(whereClauseDefs) {
    where_conditions <- lapply(whereClauseDefs, function(node) {
        oid <- xmlGetAttr(node, "OID")
        rangeCheck <- xmlChildren(node)[[1]]
        comparator <- xmlGetAttr(rangeCheck, "Comparator")

        comp_symbol <- switch(comparator,
            "EQ" = "=",
            "NE" = "!=",
            "IN" = "IN",
            "NOTIN" = "NOTIN",
            comparator
        )

        checkValue <- xmlValue(xmlChildren(rangeCheck)[[1]])
        itemOID <- xmlGetAttr(rangeCheck, "ItemOID")
        varName <- sub("IT\\.[^.]+\\.", "", itemOID)

        c(oid = oid,
          condition = sprintf("%s %s '%s' (%s)",
                            varName, comp_symbol, checkValue, checkValue))
    })

    if (length(where_conditions) > 0) {
        do.call(rbind, where_conditions)
    } else {
        matrix(character(0), ncol = 2,
              dimnames = list(NULL, c("oid", "condition")))
    }
}

add_value_list_rows <- function(doc, ns, Variable.Metadata, valueListDefs, where_map,
                                method_map, codeList_map) {
    # Pre-allocate additional_rows list with estimated size
    additional_rows <- vector("list", length(valueListDefs) * 5)  # Estimate 5 items per ValueListDef
    additional_row_count <- 0

    # Process ValueListDefs more efficiently
    for (vld in valueListDefs) {
        parentOID <- xmlGetAttr(vld, "OID")
        parts <- strsplit(parentOID, "\\.")[[1]]

        if (length(parts) >= 3) {
            dataset <- parts[2]
            varname <- parts[3]

            parent_idx <- which(Variable.Metadata$IGD_Name == dataset &
                              Variable.Metadata$ID_Name == varname)

            if (length(parent_idx) > 0) {
                parent_row <- Variable.Metadata[parent_idx[1], ]

                # Cache ItemDef lookup
                parent_itemdef <- getNodeSet(doc,
                    sprintf("//odm:ItemDef[@OID='IT.%s.%s']", dataset, varname),
                    ns)[[1]]

                is_data_value <- FALSE
                if (!is.null(parent_itemdef)) {
                    desc_node <- getNodeSet(parent_itemdef,
                        ".//odm:TranslatedText", ns)
                    if (length(desc_node) > 0 &&
                        xmlValue(desc_node[[1]]) == "Data Value") {
                        is_data_value <- TRUE
                    }
                }

                # Process all ItemRefs at once
                itemRefs <- xmlChildren(vld)[names(xmlChildren(vld)) == "ItemRef"]

                for (itemRef in itemRefs) {
                    whereClauseRef <- getNodeSet(itemRef,
                        ".//def:WhereClauseRef", ns)

                    if (length(whereClauseRef) > 0) {
                        whereClauseOID <- xmlGetAttr(whereClauseRef[[1]],
                                                   "WhereClauseOID")
                        condition_idx <- which(where_map[, "oid"] == whereClauseOID)

                        new_row <- parent_row
                        if (length(condition_idx) > 0) {
                            new_row$Where_Condition <- where_map[condition_idx,
                                                               "condition"]
                        }

                        itemdef_oid <- xmlGetAttr(itemRef, "ItemOID")
                        method_oid <- xmlGetAttr(itemRef, "MethodOID")

                        # Update row efficiently
                        mandatory <- xmlGetAttr(itemRef, "Mandatory")
                        if (!is.null(mandatory)) {
                            new_row$IR_Mandatory <- mandatory
                        }

                        # Update MethodOID if present
                        if (!is.null(method_oid)) {
                            new_row$IR_MethodOID <- method_oid
                            # Update derivation description from method_map
                            method_idx <- which(method_map$MethodOID == method_oid)
                            if (length(method_idx) > 0) {
                                derivation_desc <- method_map$Description[method_idx[1]]
                                # Update ID_OriginDescription if it's NA or empty
                                if (is.na(new_row$ID_OriginDescription) ||
                                    new_row$ID_OriginDescription == "" ||
                                    trimws(new_row$ID_OriginDescription) == "") {
                                    new_row$ID_OriginDescription <- derivation_desc
                                }
                            }
                        }

                        if (is_data_value) {
                            itemdef_node <- getNodeSet(doc,
                                sprintf("//odm:ItemDef[@OID='%s']", itemdef_oid),
                                ns)[[1]]

                            if (!is.null(itemdef_node)) {
                                codeListRef <- getNodeSet(itemdef_node,
                                    ".//odm:CodeListRef", ns)
                                if (length(codeListRef) > 0) {
                                    codeListOID <- xmlGetAttr(codeListRef[[1]],
                                                            "CodeListOID")
                                    if (!is.null(codeListOID) &&
                                        codeListOID %in% names(codeList_map)) {
                                        new_row$Controlled_Terms <-
                                            codeList_map[[codeListOID]]
                                    }
                                }
                            }
                        }

                        additional_row_count <- additional_row_count + 1
                        additional_rows[[additional_row_count]] <- new_row
                    }
                }
            }
        }
    }

    # Combine additional rows efficiently
    if (additional_row_count > 0) {
        additional_rows <- additional_rows[1:additional_row_count]
        additional_df <- do.call(rbind, additional_rows)
        Variable.Metadata <- rbind(Variable.Metadata, additional_df)
    }
    Variable.Metadata
}
