
test_that("UCSC_dbselect()", {
    result <- UCSC_dbselect("gorGor6", "ncbiRefSeqCurated")
    expect_true(is.data.frame(result))
    EXPECTED_COLNAMES <- c("bin", "name", "chrom", "strand",
                           "txStart", "txEnd", "cdsStart", "cdsEnd",
                           "exonCount", "exonStarts", "exonEnds", "score",
                           "name2", "cdsStartStat", "cdsEndStat", "exonFrames")
    expect_identical(colnames(result), EXPECTED_COLNAMES)
    expect_true(nrow(result) >= 400L)
    ## INT UNSIGNED columns must be returned as integer vectors, even
    ## with RMariaDB >= 1.4.0.
    for (col in c("txStart", "txEnd", "cdsStart", "cdsEnd", "exonCount"))
        expect_true(is.integer(result[[col]]))

    result <- UCSC_dbselect("gorGor6", "gap")
    expect_true(is.data.frame(result))
    EXPECTED_COLNAMES <- c("bin", "chrom", "chromStart", "chromEnd", "ix" ,                                "n", "size", "type", "bridge")
    expect_identical(colnames(result), EXPECTED_COLNAMES)
    expect_true(nrow(result) >= 800L)

    columns <- c("chrom", "chromStart", "chromEnd", "type")
    where <- "chrom='chrX' AND type='contig'"
    result <- UCSC_dbselect("gorGor6", "gap", columns=columns, where=where)
    expect_true(is.data.frame(result))
    expect_identical(colnames(result), columns)
    expect_true(nrow(result) >= 2L)
})

