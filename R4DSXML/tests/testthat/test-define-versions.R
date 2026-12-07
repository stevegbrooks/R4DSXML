test_that("value-level metadata keeps its original leading columns in both versions", {
    expected <- c("IR_ItemOID", "ValueListOID", "IR_OrderNumber", "IR_Mandatory")
    for (version in c("2.0", "2.1")) {
        file <- test_path("fixtures", paste0("define-adam-", version, ".xml"))
        expect_identical(head(names(getValMD(file)), length(expected)), expected)
    }
})

test_that("study metadata retains all implementation guides and their corresponding versions", {
    sdtm <- getStudyMD(test_path("fixtures", "define-sdtm-2.1.xml"))
    expect_named(sdtm, c("StudyName", "StudyDescription", "ProtocolName", "DefineVersion",
                         "StandardName", "StandardVersion"))
    expect_identical(sdtm[["StandardName"]], "SDTMIG; SDTMIG; SDTMIG-MD")
    expect_identical(sdtm[["StandardVersion"]], "3.1.2; 3.2; 1.0")
    for (version in c("2.0", "2.1")) {
        file <- test_path("fixtures", paste0("define-adam-", version, ".xml"))
        name <- if (version == "2.0") "ADaM-IG" else "ADaMIG"
        expect_identical(getStudyMD(file)[["StandardName"]], name)
        data <- getVarMD(file)
        expect_equal(sum(!is.na(data$Where_Condition)), 6L)
    }
})

test_that("the Define namespace URI identifies elements and attributes regardless of prefix", {
    file <- test_path("fixtures", "define-sdtm-2.1.xml")
    renamed <- tempfile(fileext = ".xml")
    on.exit(unlink(renamed))
    lines <- readLines(file, warn = FALSE)
    lines <- gsub("xmlns:def=", "xmlns:metadata=", lines, fixed = TRUE)
    lines <- gsub("def:", "metadata:", lines, fixed = TRUE)
    writeLines(lines, renamed, useBytes = TRUE)
    expected <- getVarMD(file)
    expect_true(any(!is.na(expected$ID_DisplayFormat)))
    expect_identical(getVarMD(renamed), expected)
    expect_identical(getDLMD(renamed), getDLMD(file))
    expect_identical(getStudyMD(renamed), getStudyMD(file))
    writeLines(gsub("http://www.cdisc.org/ns/def/v2.1", "http://www.cdisc.org/ns/def/v3.0",
                    lines, fixed = TRUE), renamed, useBytes = TRUE)
    expect_error(getVarMD(renamed), "Unsupported Define-XML namespace")
})

test_that("optional class and description are read on their own dataset", {
    file <- tempfile(fileext = ".xml")
    on.exit(unlink(file))
    writeLines(paste0(
        '<ODM xmlns="http://www.cdisc.org/ns/odm/v1.3"><Study><MetaDataVersion ',
        'xmlns:x="http://www.cdisc.org/ns/def/v2.1" x:DefineVersion="2.1.0">',
        '<ItemGroupDef OID="G1" Name="A" x:Structure="One per visit"><Description>',
        '<TranslatedText>无标签</TranslatedText></Description></ItemGroupDef>',
        '<ItemGroupDef OID="G2" Name="B"><x:Class Name="FINDINGS"/>',
        '<x:leaf ID="L"><x:title>Data file B</x:title></x:leaf></ItemGroupDef>',
        '</MetaDataVersion></Study></ODM>'
    ), file, useBytes = TRUE)
    d <- getDLMD(file)
    expect_identical(d$IGD_Name, c("A", "B"))
    expect_identical(d$IGD_Description, c("无标签", NA_character_))
    expect_identical(d$IGD_Class, c(NA_character_, "FINDINGS"))
    expect_identical(d$IGD_title, c(NA_character_, "Data file B"))
    expect_identical(d$IGD_Structure, c("One per visit", NA_character_))
    expect_identical(getStudyMD(file)[["StandardName"]], NA_character_)
})
