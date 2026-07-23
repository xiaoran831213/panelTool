#' Scan a panel book from longitudinal data subject IDs and assessment times
#'
#' Scan the subjects and the timing of their longitudinal assessments to build a
#' book of panels, where irregularly scheduled observations per subject align to
#' a pre-specified schedule of panel visits, while minimizing the delays between
#' actual timing and scheduled timing as much as possible.
#'
#' Notice: each assessment of a subject, not only the first, can be treated as a
#' baseline, so later assessments may try to align to the scheduled visit timing
#' as follow up panels. Sometimes, a baseline shifted away from the very initial
#' assessment actually result in finer alignments - with shorter overall delays,
#' despite shrinking the total lengths of follow-up.
#'
#' Notice: the panel schedules are not limited to fixed intervals, but flexible.
#' For example, `365.24 / c(4, 4, 2, 1)` denotes two quarters followed by half a
#' year, than a full year of follow-up panel re-visits.
#'
#' The function returns a `data.frame` bookkeeping the alignments:
#' * integer indices of assessments chosen as the baseline and follow-up panels,
#' as their nature order of appearance in the original longitudinal data.
#' * delays between the scheduled panel visit time and actual time of assessment
#' aligned to the said panel, where
#'   - negative means the assessment pre-dating the panel.
#'   - positive means the assessment postdating the panel.
#'   - zero means a perfect alignment of the assessment to the panel.
#' * one based panel sequencing, so the assessment chosen as the baseline is #1,
#' later assessments aligned to the follow-up panels are #2, #3,...; gaps in the
#' sequence correspond to gaps in the schedule not aligned by an assessment.
#'
#' @param sid subject identifiers.
#' @param toa assessments times as days or dates.
#' @param int panel schedule as intervals (default: 3-month fixed)
#' @param verbose verbosity level for progress reporting (0 = silent)
#' @return a `data.frame` catalog how the assessments align to panels.
#' \describe{
#'   \item{SID}{subject identifier}
#'   \item{BSI}{row# of assessments treated as baselines panels.}
#'   \item{FLI}{row# of assessments aligned to follow-up panels.}
#'   \item{BST}{time of assessments treated as baselines panels.}
#'   \item{FLT}{time of assessments aligned to follow-up panels.}
#'   \item{LEB}{lag since a subject entry to its baselines.}
#'   \item{LBF}{lag since a baseline time to its follow-up.}
#'   \item{SVB}{in-subject visit count of baselines assessments.}
#'   \item{SVF}{in-subject visit count of follow-up assessments.}
#'   \item{PNL}{panel sequence number.}
#'   \item{PND}{panel schedule timing.}
#'   \item{DLY}{delay between schedules and aligned assessments.}
#' }
#' @examples
#' int <- 365.24 / c(4, 4, 2, 1) # 2 quarters, a half, then a full year
#' pb1 <- panel_scan(ex1[["cid"]], ex1[["doa"]], int)
#' pb1[1:20, ]
#' @export
panel_scan <- function(sid, toa, int=365.24/4, verbose=0) {
    ## sanity check
    stopifnot(is.numeric(toa) ||
              inherits(toa, c("POSIXlt", "POSIXt", "Date")))
    stopifnot(all(int > 0))
    ## separate clients with single- and multi-visits; index the nature order.
    nvs <- unsplit(lapply(split(toa, sid), length), sid) # visit counts
    dat <- data.frame(SID=sid, TOA=toa, IDX=seq_along(sid))
    svs <- subset(dat, nvs == 1L)              # client with a single visit
    mvs <- subset(dat, !IDX %in% svs[["IDX"]]) # client with multiple visits
    mvs <- mvs[with(mvs, order(SID, TOA)), ]   # sort by client, then date
    ## ----------------------------- panel grid ----------------------------- ##
    los <- with(mvs, tapply(TOA, SID, function(x) x[length(x)] - x[1]))
    ## extend the last interval until panel days exceeds maximum length of stay
    pnd <- cumsum(int) # initial grid by intervals
    M <- length(pnd)   # initial grid length / number of intervials
    L <- int[M]        # pick the last interval to extend the grid
    pnd <- c(0, pnd[-M], seq(pnd[M], ceiling(max(los) / L) * L, L))
    names(pnd) <- paste0("P", chartr(" ", "0", format(seq_along(pnd))))
    ## ------------------------------ alignment ----------------------------- ##
    mat <- split(mvs, mvs[["SID"]]) # split the data by subjects
    N <- length(mat)                # number of subjects
    for(k in seq_len(N)) {
        ## ---------------------- unpack data elements ----------------------- --
        SID <- names(mat)[k]     # subject IDs
        TOA <- mat[[k]][, "TOA"] # assessment - time of visit
        IDX <- mat[[k]][, "IDX"] # assessment - row# in the data
        LOS <- los[k]            # subject - length of stay
        TOE <- TOA[1]            # subject - time of entry
        ## --------------- days since baselines to follow ups --------------- --
        M <- seq_along(TOA)      # visit counter
        i <- rep.int(M, rev(M))  # every assessment can be a chosen baseline!
        j <- sequence(rev(M), M) # later assessment may be potent follow-ups!
        BST <- TOA[i]            # chosen baselines - actual assessment time.
        FLT <- TOA[j]            # potent follow-up - actual assessment time.
        BSI <- IDX[i]            # chosen baselines - longitudinal data row #
        FLI <- IDX[j]            # potent follow-up - longitudinal data row #
        SVB <- M[i]              # within-subject: visit counter at baselines
        SVF <- M[j]              # within-subject: visit counter at follow-up
        LEB <- BST - TOE         # lag since entery to the chosen baselines
        LBF <- FLT - BST         # lag since one baseline to its follow-ups
        ## ---------------------------- alignment --------------------------- --
        PND <- pnd[seq_len(which(LOS <= pnd)[1])]      # panel schedules
        DLY <- outer(LBF, PND, `-`)                    # pairwised delay
        PNL <- max.col(-abs(DLY), ties.method="first") # min-delay alignment
        DLY <- LBF - PND[PNL]                          # delay remained
        PND <- PND[PNL]                                # schedule remained
        ## --------- pack up & keep the nearest follow up per-panel --------- --
        res <- data.frame(SID, BSI, FLI, BST, FLT, SVB, SVF, LEB, LBF,
                          PNL, PND, DLY)
        res <- res[order(BSI, PNL, abs(DLY)), ] # minimum delay per-panel
        res <- subset(res, !duplicated(interaction(BSI, PNL)))
        ## return and print out
        mat[[k]] <- res
        if(verbose > 0 && k %% 1000 == 0) {
            cat(sprintf("[%6d/%6d(%%%4.1f)] Aligned: %s\n", k, N, k/N*100, SID))
        }
    }
    mat <- cmb_dfs(mat) # fast combine - no overhead (do not use rbind!)
    ## ------------- recombine with clients with a single visit ------------- ##
    ## a single visit - a baseline aligned to itself without delay
    tmp <- with(svs, {
        data.frame(SID, BSI=IDX, FLI=IDX,  BST=TOA, FLT=TOA, SVB=1, SVF=1,
                   LEB=0L, LBF=0L, PNL=1L, PND=0, DLY=0)
    })
    mat <- rbind(tmp, mat)
    ## -------------------------- pack up & return -------------------------- ##
    mat <- mat[with(mat, order(BSI, PNL)), ]
    stopifnot(unique(mat$BSI) == dat$IDX)
    stopifnot(unique(mat$SID) == unique(dat$SID))
    rownames(mat) <- with(mat, sprintf("B%sP%s", pad_nms(BSI), pad_nms(PNL)))
    mat
}

#' Extract panel meta-data in wide format
#'
#' Extract metadata from a panel book in wide-format, where each row corresponds
#' to an original assessment treated as a baseline panel, and, each cell in that
#' row corresponds to an assessment past the baseline and aligned to a follow-up
#' panel with minimum delay.
#'
#' The metadata in wide-format is most useful as a boolean mask over wide-format
#' data extracted by `panel_wide_data`, for example, to shut off values observed
#' too far delayed from any scheduled panel visit to enforce timing accuracy.
#'
#' All metadata fields in a panel book created by `panel_scan` can be extracted,
#' however, the most meaningful fields may be the following
#' \describe{
#'   \item{BST}{time of assessments treated as baselines panels.}
#'   \item{FLT}{time of assessments aligned to follow-up panels.}
#'   \item{LEB}{lag since a subject entry to its baselines.}
#'   \item{LBF}{lag since a baseline time to its follow-up.}
#'   \item{SVB}{in-subject visit count of baselines assessments.}
#'   \item{SVF}{in-subject visit count of follow-up assessments.}
#'   \item{PNL}{panel sequence number.}
#'   \item{PND}{panel schedule timing.}
#'   \item{DLY}{delay between schedules and aligned assessments.}
#' }
#' Notice: when `BST` or `FLT` is Date, the output are integers since a R-matrix
#' does not support a "Date" mode.
#'
#' @param pbook a panel book returned by `panel_scan`.
#' @param field metadata field returned by `panel_scan`.
#' @param ... the variables to be aligned and extracted.
#' @param gap.value placeholder for gaps (default: NA)
#' @return A matrix rows = baselines, columns = panels * variables
#'
#' @examples
#' ## derive and subset a panel book
#' pb1 <- panel_scan(ex1[["cid"]], ex1[["doa"]]) # per 3-month panel book
#' pb2 <- subset(pb1, PNL %in% c(1, 3, 5, 7, 9)) # per 6-month extraction
#' 
#' ## variables in wide format - two examples.
#' wf2 <- panel_wide_data(pb2, ex1[, c("abc", "xyz")])
#'
#' #' ## meta-data in wide-format - the delays
#' dly <- panel_wide_meta(pb2, "DLY")
#'
#' ## block observations delayed for more than 30d since a scheduled panel
#' wf3 <- wf2
#' wf3[abs(dly) > 30] <- -99
#'
#' ## equivalently, further subset the panel book
#' pb4 <- subset(pb2, abs(DLY) <= 30)
#' wf4 <- panel_wide_data(pb4, ex1[, c("abc", "xyz")])
#' wf4[is.na(wf4) & !is.na(wf2)] <- -99
#'
#' wf2[1:7, ]
#' dly[1:7, ]
#' wf3[1:7, ]
#' wf4[1:7, ]
#' @export
panel_wide_meta <- function(pbook, field, gap.value=NULL, ...) {
    ## missing place holder
    if(length(gap.value) < 1L) gap.value <- NA_integer_
    ## row-baselines * col-follow-ups
    i <- pbook[["BSI"]]                 # output row index - baselines
    j <- pbook[["PNL"]]                 # output col index - panels
    bsi <- sort(unique(i))              # unique row index - baselines
    pnl <- sort(unique(j))              # unique col index - panels
    N <- length(bsi)                    # output row count
    M <- length(pnl)                    # output col count
    RNM <- sprintf("B%s", pad_nms(bsi)) # output row names - baselines
    CNM <- sprintf("P%s", pad_nms(pnl)) # output col names - panels
    ## extract
    ij <- cbind(as.integer(factor(i)), as.integer(factor(j)))
    r <- matrix(gap.value, N, M, dimnames=list(RNM, CNM))
    r[ij] <- pbook[[field]]
    r
}

#' Align longitudinal variables to panels in wide-format
#'
#' With a panel book build by `panel_scan` from subject IDs and assessment times
#' in a longitudinal data, extract variables into a wide-format panel matrix, so
#' each variable expands to multiple columns of observations aligned to the time
#' schedule of baseline and follow-up panels.
#'
#' In the output panel data matrix, the number of rows is the number of baseline
#' panels in the book, the number of columns is the number of supplied variables
#' in the longitudinal data times the number of panels. The row names are nature
#' row index in the longitudinal data; a default column names is "VAR.P0#" where
#' "VAR" points to a longitudinal data variable and "P0#" is a zero-padded panel
#' number prefixed by letter "P".
#'
#' @param pbook a panel book returned by `panel_scan`.
#' @param ... the variables to be aligned and extracted.
#' @param gap.value placeholder for gaps (default: NA)
#' @return matrix with rows = baselines and columns = variables * panels
#'
#' @examples
#' pb1 <- panel_scan(ex1[["cid"]], ex1[["doa"]]) # per 3-month panel book
#' pb2 <- subset(pb1, PNL %in% c(1, 3, 5, 7))    # per 6-month extraction
#' 
#' # Organize all observations into wide format
#' m6x <- panel_wide_data(pb2, ex1[, c("abc", "xyz")])
#' @export
panel_wide_data <- function(pbook, ..., gap.value=NULL) {
    ## missing place holder
    if(length(gap.value) < 1L) gap.value <- NA_integer_
    ## gather the data, deparse variable names.
    dat <- data.frame(...)
    rnm <- rownames(dat) # row names
    ## essential elements
    i <- pbook[["BSI"]]    # output row index - baselines (observations)
    j <- pbook[["PNL"]]    # output col index - panels
    k <- pbook[["FLI"]]    # source row index - follow up at baseline:panel
    bsi <- sort(unique(i)) # unique baselines (sorted)
    pnl <- sort(unique(j)) # unique panels    (sorted)
    N <- length(bsi)       # output row count
    M <- length(pnl)       # output col count
    ## indices and names
    ij <- cbind(as.integer(factor(i)), as.integer(factor(j)))
    RNM <- rnm[bsi]
    PNM <- sprintf("P%s", pad_nms(pnl)) # panel name suffix
    ## expand every variable to multi-column: baseline + follow up panels
    for(. in names(dat)) {
        x <- dat[[.]]
        r <- matrix(gap.value, N, M, dimnames=list(RNM, PNM))
        r[ij] <- x[k]
        ## special treatment for dates
        if(inherits(x, "Date")) {
            r <- apply(r, 2, as.Date, simplify=FALSE)
        }
        dat[[.]] <- as.data.frame(r)
    }
    r <- as.matrix(dat)
    r
}

#' Summarize the panels
#'
#' Given one panel book, summarize every assessment in the original longitudinal
#' data as a baseline panel followed by zero or more follow-up panels aligned by
#' later assessments.
#'
#' Each row in the summary reports within-subject characteristics of an original
#' assessment, and since the assessment is seen as a baseline panel, the summary
#' then reports the properties of follow-up panels aligned by later assessments.
#'
#' If all baselines in the panel book is retained, the summary can be be one to
#' one row aligned with the original longitudinal data.
#' 
#' @param pbook a panel book returned by `panel_scan`.
#' @param ... Additional arguments passed to methods
#' @return a `data.frame` summarizes each observation as a baseline panel:
#' \describe{
#'   \item{IDX}{index in the original longitudinal data.}
#'   \item{SID}{subject identifier.}
#'   \item{TOE}{time of subject entry.}
#'   \item{TOA}{time of assessment, as a baseline panel.}
#'   \item{LEB}{lag since subject entry to the baseline.}
#'   \item{NPL}{number of panels (baseline + follow-up).}
#'   \item{MPL}{maximum panel number reached}
#'   \item{LOF}{length of follow-up since the baseline.}
#'   \item{LDL}{largest delay of assessment aligned to a panel.}
#' }
#' @examples
#' ## derive and subset a panel book
#' pb1 <- panel_scan(ex1[["cid"]], ex1[["doa"]]) # per 3-month panel book
#' pb2 <- subset(pb1, PNL %in% c(1, 3, 5, 7, 9)) # per 6-month extraction
#' ## summarize
#' panel_summary(pb2)
#' @export
panel_summary <- function(pbook, ...) {
    ## ---------------------------- preparation ----------------------------- ##
    ## sort the book by order of assessments (baselines) and follow-ups.
    dat <- pbook[with(pbook, order(BSI, PNL)), ] #
    ## helpers
    fst <- function(x) x[1]                 # first
    lst <- function(x) x[length(x)]         # last
    mxm <- function(x) x[which.max(abs(x))] # value of maximum magnitude
    len <- length                           # length
    ## flood the workspace with the panel book
    SID <- dat[["SID"]] # subject ID
    BSI <- dat[["BSI"]] # baseline index in the longitudinal data
    BST <- dat[["BST"]] # baseline assessment time
    LEB <- dat[["LEB"]] # lag between subject entry and its baselines
    LBF <- dat[["LBF"]] # lag between a baseline and its follow-ups
    PNL <- dat[["PNL"]] # one-based panel numbering
    DLY <- dat[["DLY"]] # delay since a scheduled panel to aligned assessment
    ## -------------- assessment (i..e, baselines) level stats -------------- ##
    GRP <- factor(dat[["BSI"]]) # group by baselines
    stt <- list(
        IDX = tapply(BSI, GRP, fst), # index in the original longitudinal data
        SID = tapply(SID, GRP, fst), # subject identifier
        TOA = tapply(BST, GRP, fst), # time of assessment, as a baseline panel
        LEB = tapply(LEB, GRP, fst), # lag since subject entry to the baseline
        NPL = tapply(PNL, GRP, len), # number of panels (baseline + follow-up)
        MPL = tapply(PNL, GRP, lst), # maximum panel number
        LOF = tapply(LBF, GRP, lst), # length of follow-up since the baseline
        LDL = tapply(DLY, GRP, mxm)) # largest delay of an aligned assessment
    ## special treatment for R-Date
    if(inherits(BST, "Date")) {
        stt[["TOA"]] <- as.Date(stt[["TOA"]])
    }
    ## pack up
    stt <- as.data.frame(stt)
    stt
}

# LocalWords:  param sid toa BSI FLI BST LEB LBF SVB SVF PNL PND DLY POSIXlt
# LocalWords:  POSIXt unsplit lapply svs mvs tapply pnd chartr sprintf dfs nms
# LocalWords:  rbind pbook dly abc xyz bsi pnl RNM dimnames deparse rnm PNM
# LocalWords:  NPL MPL LOF LDL fst lst mxm GRP stt
