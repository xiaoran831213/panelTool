test_that("panel_scan works with basic input", {
    data(ex1)
    pbook <- panel_scan(ex1$cid, ex1$doa, int=365.24/4)
    expect_true(is.data.frame(pbook))
    expect_true(all(c("SID", "BSI", "FLI", "PNL", "DLY") %in% names(pbook)))
    expect_true(max(pbook$PNL) > 1)
    expect_true(all(pbook$DLY < 365.24/8))
})

test_that("panel_wide_meta & panel_wide_data output wide matrices", {
    data(ex1)
    ## scan a panel book, then subset
    pb1 <- panel_scan(ex1$cid, ex1$doa, int=365.24/4) # per 3-mon interval
    pb2 <- subset(pb1, PNL %in% c(1, 3, 5, 7))        # per 6-mon, up to 4
    
    ## metadata to wide-format - delay of assessment from aligned panel
    dly <- panel_wide_meta(pb2, "DLY")
    expect_true(is.matrix(dly))
    expect_true(all(na.omit(as.vector(t(dly))) == pb2$DLY))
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
