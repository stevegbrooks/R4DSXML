test_that("attribute lookup preserves XML's handling of namespace prefixes and missing values", {
    doc <- XML::xmlParse('<r xmlns:p="urn:fields"><i name="plain" p:name="qualified"/><i/></r>')
    nodes <- XML::getNodeSet(doc, "/r/i")
    expect_identical(getAttr(nodes, "name"), c("plain", NA_character_))
    expect_identical(getAttr(nodes, "p:name"), c("qualified", NA_character_))
    expect_identical(getAttr(nodes, "missing"), rep(NA_character_, 2))
    expect_identical(getAttr(list(), "name"), character())
})

test_that("relative XPath reads each sibling in its own context", {
    doc <- XML::xmlParse('<r xmlns:p="urn:fields"><i><p:v>A</p:v></i><i/><i><p:v>B</p:v></i></r>')
    nodes <- XML::getNodeSet(doc, "/r/i")
    ns <- c(p = "urn:fields")
    expect_identical(getVal(nodes, "./p:v", ns), c("A", NA_character_, "B"))
    expect_identical(getVal(list(), "./p:v", ns), character())
})
