## code to prepare `psp_ex1` dataset goes here
psp_ex1 <- local({
    cid <- c(2L, 2L, 2L, 2L, 2L, 2L, 2L, 1L, 2L, 1L, 2L, 2L, 2L, 2L, 2L, 2L,
             3L, 2L, 1L, 2L, 1L, 2L, 3L, 2L, 1L, 2L, 3L, 1L, 2L, 3L, 2L, 2L,
             3L, 2L, 3L, 2L, 3L, 3L, 3L, 3L, 3L, 3L, 4L, 5L, 6L)
    cid <- c("Dave", "Olga", "Ryan", "Tong", "Xiao", "Rane")[cid]
    doa <- as.Date(c(
        "2012-06-26", "2012-09-26", "2013-02-12", "2013-08-01", "2014-01-03",
        "2014-05-15", "2014-11-01", "2014-11-20", "2015-03-03", "2015-03-17",
        "2015-05-05", "2015-06-15", "2015-12-01", "2016-02-29", "2016-06-05",
        "2016-11-01", "2016-11-22", "2017-02-25", "2017-02-28", "2017-06-09",
        "2017-07-25", "2017-07-26", "2017-10-17", "2018-01-01", "2018-01-30",
        "2018-03-02", "2018-04-01", "2018-07-27", "2018-08-01", "2018-09-17",
        "2018-10-15", "2018-12-20", "2019-02-06", "2019-06-01", "2019-07-31",
        "2019-11-01", "2020-01-14", "2020-05-04", "2020-06-10", "2020-12-01",
        "2021-05-01", "2021-11-01", "2020-06-03", "2018-09-11", "2016-04-15"))
    set.seed(1001)
    ## variable #1
    b10 <- unsplit(as.list(runif(6)), cid) # intercept
    b11 <- unsplit(as.list(rnorm(6)), cid) # time effect
    x11 <- lapply(split(doa, cid), \(x) as.integer(x - min(x)) / 365.24)
    x11 <- unsplit(x11, cid)
    abc <- round(b10 + x11 * b11, 1)
    ## variable #2
    b20 <- unsplit(as.list(runif(6)), cid) # intercept
    b21 <- unsplit(as.list(rnorm(6)), cid) # time effect
    x21 <- lapply(split(doa, cid), \(x) as.integer(x - min(x)) / 365.24)
    x21 <- unsplit(x21, cid)
    xyz <- round(b20 + x21 * b21, 1)
    data.frame(cid, doa, abc, xyz, row.names=paste(cid, doa, sep=":"))
})
usethis::use_data(psp_ex1, overwrite = TRUE)
