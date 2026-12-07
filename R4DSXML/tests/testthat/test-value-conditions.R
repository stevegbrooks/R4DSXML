test_that("invalid value-level references and comparators identify the offending value", {
    source <- readLines(test_path("fixtures", "define-adam-2.1.xml"), warn = FALSE)
    file <- tempfile(fileext = ".xml")
    on.exit(unlink(file))
    edits <- list(
        c('ValueListOID="VL.ADQSADAS.AVAL"', 'ValueListOID="missing-list"', "missing-list"),
        c('WhereClauseOID="WC.ADQSADAS.AVAL.ACTOT"', 'WhereClauseOID="missing-clause"', "missing-clause"),
        c('ItemOID="IT.ADQSADAS.AVAL.ACTOT"', 'ItemOID="missing-value-item"', "missing-value-item"),
        c('def:ItemOID="IT.ADQSADAS.PARAMCD"', 'def:ItemOID="missing-range-item"', "missing-range-item"),
        c('Comparator="IN"', 'Comparator="INVALID"', "INVALID in WC.ADQSADAS.AVAL.ACITM01-ACITM14")
    )
    for (edit in edits) {
        line <- match(TRUE, grepl(edit[1L], source, fixed = TRUE))
        xml <- source
        xml[line] <- sub(edit[1L], edit[2L], xml[line], fixed = TRUE)
        writeLines(xml, file, useBytes = TRUE)
        expect_error(getVarMD(file), edit[3L], fixed = TRUE)
    }
})

test_that("shared lists contribute complete conditions to every parent dataset", {
    data <- getVarMD(test_path("fixtures", "define-sdtm-2.0.xml"))
    conditions <- data[!is.na(data$Where_Condition), ]
    expect_equal(nrow(conditions), 179L)
    qs <- subset(conditions, ID_Name == "QSORRES")
    expect_equal(as.integer(table(qs$IGD_Name)[c("QSCG", "QSCS", "QSMM")]), rep(28L, 3L))
    expect_true(any(grepl("LBCAT = 'CHEMISTRY'", conditions$Where_Condition, fixed = TRUE) &
                    grepl("LBSPEC = 'BLOOD'", conditions$Where_Condition, fixed = TRUE) &
                    grepl("LBTESTCD = 'BILI'", conditions$Where_Condition, fixed = TRUE)))
})

test_that("value-level methods, predecessor text and absent descriptions belong to the value", {
    data <- getVarMD(test_path("fixtures", "define-adam-2.0.xml"))
    values <- data[!is.na(data$Where_Condition), ]
    items <- values[values$IR_MethodOID %in% "MT.ADQSADAS.AVAL.ACITM01-ACITM14", ]
    expect_identical(items$ID_OriginDescription, "QS.QSSTRESN where QSTESTCD=PARAMCD")
    expect_match(items$Where_Condition, "ACITM14", fixed = TRUE)
    seq <- subset(values, ID_Name == "QSSEQ")
    expect_true(all(is.na(seq$IR_MethodOID)))
    expect_equal(sort(seq$ID_OriginDescription, na.last = TRUE), c("QS.QSSEQ", NA_character_))
})

test_that("origins retain types, multiline text and the position of a missing description", {
    doc <- XML::xmlParse(paste0(
        '<ODM xmlns="http://www.cdisc.org/ns/odm/v1.3" xmlns:def="http://www.cdisc.org/ns/def/v2.0">',
        '<ItemDef/><ItemDef><def:Origin Type="Assigned"/></ItemDef>',
        '<ItemDef><def:Origin Type="Assigned"><Description><TranslatedText></TranslatedText>',
        '</Description></def:Origin></ItemDef>',
        '<ItemDef><def:Origin Type="Assigned"><Description><TranslatedText> \t\n </TranslatedText>',
        '</Description></def:Origin></ItemDef>',
        '<ItemDef><def:Origin Type="Collected"/><def:Origin Type="Predecessor">',
        '<Description><TranslatedText>  line 1\nline 2  </TranslatedText></Description>',
        '</def:Origin></ItemDef></ODM>'
    ), asText = TRUE)
    ns <- c(ns = "http://www.cdisc.org/ns/odm/v1.3", def = "http://www.cdisc.org/ns/def/v2.0")
    origins <- getOrigin(XML::getNodeSet(doc, "//ns:ItemDef", ns), ns)
    expect_identical(origins[[1L]], c(NA_character_, "Assigned", "Assigned", "Assigned",
                                       "Collected\nPredecessor"))
    expect_identical(origins[[2L]], c(rep(NA_character_, 4L), "\n  line 1\nline 2  "))
})

test_that("alternative where clauses retain their grouping and quoted list members", {
    file <- tempfile(fileext = ".xml")
    on.exit(unlink(file))
    writeLines(paste0(
        '<ODM xmlns="http://www.cdisc.org/ns/odm/v1.3" xmlns:def="http://www.cdisc.org/ns/def/v2.1">',
        '<Study><MetaDataVersion def:DefineVersion="2.1.0">',
        '<ItemGroupDef OID="group" Name="A"><ItemRef ItemOID="key" OrderNumber="1"/>',
        '<ItemRef ItemOID="variable" OrderNumber="2"/></ItemGroupDef>',
        '<ItemDef OID="key" Name="KEY"/><ItemDef OID="variable" Name="VALUE">',
        '<def:ValueListRef ValueListOID="list"/></ItemDef><ItemDef OID="value" Name="VALUE"/>',
        '<def:ValueListDef OID="list"><ItemRef ItemOID="value"><def:WhereClauseRef WhereClauseOID="w2"/>',
        '<def:WhereClauseRef WhereClauseOID="w1"/></ItemRef></def:ValueListDef>',
        '<def:WhereClauseDef OID="w1"><RangeCheck def:ItemOID="key" Comparator="IN">',
        "<CheckValue>z</CheckValue><CheckValue>a'b</CheckValue></RangeCheck></def:WhereClauseDef>",
        '<def:WhereClauseDef OID="w2"><RangeCheck def:ItemOID="key" Comparator="EQ">',
        '<CheckValue>other</CheckValue></RangeCheck></def:WhereClauseDef></MetaDataVersion></Study></ODM>'
    ), file)
    rows <- getVarMD(file)
    expect_identical(stats::na.omit(rows$Where_Condition)[[1L]],
                     "(KEY = 'other') OR (KEY IN ('a''b', 'z'))")
    expect_equal(sum(!is.na(rows$Where_Condition)), 1L)
})
