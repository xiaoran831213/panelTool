test_that("panel_scan works with basic input", {
    data(ex1)
    NMS <- c("SID", "BSI", "FLI", "BST", "FLT", "SVB", "SVF", "LEB", "LBF",
             "PNL", "PND", "DLY")
    pb1 <- panel_scan(ex1$cid, ex1$doa, int=365.24/4)
    expect_true(is.data.frame(pb1))
    expect_true(all(NMS %in% names(pb1)))
    expect_true(max(pb1$PNL) > 1)
    ## the first baseline must have zero within-subject lag
    expect_true(all(with(pb1, LEB[SVB==1] == 0)))
    ## the first panel must have zero lag since a baseline
    expect_true(all(with(pb1, LBF[PNL==1] == 0)))
    ## follow-ups must always be behind baselines
    expect_true(all(pb1$FLT >= pb1$BST))
    ## an assessment should never align to a panel further away.
    expect_true(all(pb1$DLY < 365.24/8))
    ## preserve the nature order of appearance
    expect_true(all(unique(pb1[, c("SID", "BST")]) == ex1[, c("cid", "doa")]))
})

test_that("panel_wide_* output wide matrices", {
    data(ex1)
    ## scan a panel book, then subset
    pb1 <- panel_scan(ex1$cid, ex1$doa, int=365.24/4) # per 3-mon interval
    pb2 <- subset(pb1, PNL %in% c(1, 3, 5, 7))        # per 6-mon, up to 4
    ## metadata to wide-format - delay of assessment from aligned panel
    dly <- panel_wide_meta(pb2, "DLY")
    expect_true(is.matrix(dly))
    expect_true(all(na.omit(as.vector(t(dly))) == pb2$DLY))
    ## column names should be formated as "P0#".
    expect_true(all(colnames(dly) == sprintf("P%02d", c(1, 3, 5, 7))))
    ## variable to wide format - two examples.
    wf2 <- panel_wide_data(pb2, ex1[, c("abc", "xyz")])
    expect_true(is.matrix(wf2))
    expect_true(ncol(wf2) == length(unique(pb2$PNL)) * 2)
    expect_true(nrow(wf2) == length(unique(pb2$BSI)))
    expect_true(nrow(wf2) == nrow(ex1))
    ## block observations delayed for more than 30 days
    wf3 <- wf2
    msk <- abs(dly) > 30
    wf3[msk] <- NA
    ## the delay mask should broadcast to both variable
    expect_true(sum(is.na(wf3) - is.na(wf2)) == sum(msk, na.rm=TRUE) * 2)
    ## alternatively, subet panel book further
    pb4 <- subset(pb2, abs(DLY) <= 30)
    wf4 <- panel_wide_data(pb4, ex1[, c("abc", "xyz")])
    expect_true(all.equal(wf4, wf3))
})

test_that("panel_summary output", {
    data(ex1)
    ## scan a panel book, then subset
    pb1 <- panel_scan(ex1$cid, ex1$doa, int=365.24/4) # per 3-mon interval
    pb2 <- subset(pb1, PNL %in% c(1, 3, 5, 7))        # per 6-mon, up to 4
    pb3 <- subset(pb2, abs(DLY) <= 30)                # delay <= one month
    ## summaries
    ps1 <- panel_summary(pb1)
    ps2 <- panel_summary(pb2)
    ps3 <- panel_summary(pb3)
    ## filter check
    expect_true(max(ps2$NPL <= 4) && max(ps2$MPL <= 7))
    expect_true(max(ps3$LDL) <= 30)
    ## since no baseline but follow-ups were filtered, all assessments remain
    expect_true(all(ps1[, c("SID", "TOA")] == ex1[, c("cid", "doa")]))
    expect_true(all(ps2[, c("SID", "TOA")] == ex1[, c("cid", "doa")]))
    expect_true(all(ps3[, c("SID", "TOA")] == ex1[, c("cid", "doa")]))
    ## shorterning length of follow up
    expect_true(max(ps1$LOF) >= max(ps2$LOF))
    expect_true(max(ps2$LOF) >= max(ps3$LOF))
    ## reduced largest delay
    expect_true(max(ps2$LDL) >= max(ps3$LDL))
})
