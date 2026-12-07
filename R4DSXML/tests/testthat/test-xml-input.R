test_that("every XML reader explicitly disables XInclude", {
    parsed <- character()
    local_mocked_bindings(xmlTreeParse = function(file, ..., xinclude = TRUE) {
        expect_identical(xinclude, FALSE)
        parsed <<- c(parsed, file)
        XML::xmlTreeParse(file, ..., xinclude = FALSE)
    }, .package = "R4DSXML")

    define <- test_path("fixtures", "define-sdtm-2.1.xml")
    arm <- test_path("fixtures", "define-arm-2.0.xml")
    for (reader in list(getStudyMD, getDLMD, getVarMD, getValMD, getCT)) {
        parsed <- character()
        reader(define)
        expect_true(define %in% parsed)
    }
    for (reader in list(getAR, getARDISP)) {
        parsed <- character()
        reader(arm)
        expect_true(arm %in% parsed)
    }

    dataset <- test_path("fixtures", "dataset-xml", "dm.xml")
    metadata <- test_path("fixtures", "dataset-xml", "define.xml")
    parsed <- character()
    read.dataset.xml(dataset, metadata)
    expect_setequal(parsed, c(dataset, metadata))
})
