#' Example 1: longitudinal assessment for 6 person
#'
#' A simulated longitudinal dataset with 6 clients and 45 observations, designed
#' to demonstrate pseudo-panel construction.
#'
#' @format A data.frame with $45$ rows and $4$ columns:
#' \describe{
#'   \item{cid}{Character vector of client identifiers}
#'   \item{doa}{Date vector of assessment dates}
#'   \item{abc}{A simulated measurement at each assessment}
#'   \item{xzy}{A simulated measurement at each assessment}
#' }
#' @source Simulated data generation using standard R distributions.
#' @keywords datasets
"ex1"

#' Build a panel book from subject IDs and assessment timings.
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
#' Notice: the panel schedules are flexiable and not limited to fixed intervals.
#' For example, `365.24 / c(4, 4, 2, 1)` denotes two quarters followed by half a
#' year, than a full year of follow-up panel re-visits.
#'
#' The function returns a `data.frame` bookkeeping the alignments:
#' * integer indices of assessments chosen as the baseline and follow-up panels,
#' as their nature order of appearance in the original longitudinal data.
#'
#' * delay between the scheduled panel visit time and actual time of assessment
#' aligned to the said panel, where a
#'   - negative means the assessment predating the panel.
#'   - positive means the assessment postdating the panel.
#'   - zero means perfect alignment.
#' * one based panel sequencing, so the assessment chosen as the baseline is #1,
#' later assessments aligned to the follow-up panels are #2, #3,...; gaps in the
#' sequence correspond to gaps in the schedule not aligned to an assessment.
#'
#' @param sid client identifiers.
#' @param toa time of assessments as days or dates.
#' @param int panel schedule as intervals (default: 3-month fixed)
#' @param verbose verbosity level for progress reporting (0 = silent)
#' @return A `data.frame` catalog how assessments align to panels.
#' \describe{
#'   \item{SID}{subject identifier}
#'   \item{BSI}{row# of assessments treated as baselines panels.}
#'   \item{FLI}{row# of assessments aligned to follow-up panels.}
#'   \item{BST}{time of assessments treated as baselines panels.}
#'   \item{FLT}{time of assessments aligned to follow-up panels.}
#'   \item{LSB}{lag since a subject entry to its baselines.}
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
    los <- with(mvs, tapply(TOA, SID, \(x) x[length(x)] - x[1]))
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
        ## ---------------------- upack data elements ----------------------- --
        SID <- names(mat)[k]     # subject IDs
        TOA <- mat[[k]][, "TOA"] # assessment - time of visit
        IDX <- mat[[k]][, "IDX"] # assessment - row# in the data
        LOS <- los[k]            # subject - length of stay
        TOE <- TOA[1]            # subject - time of entry
        ## --------------- days since baselines to follow ups --------------- --
        M <- seq_along(TOA)      # visit counter
        i <- rep.int(M, rev(M))  # every assessment is a baseline!
        j <- sequence(rev(M), M) # later assessment may be follow-ups.
        BST <- TOA[i]            # baselines - actual timing
        FLT <- TOA[j]            # follow-up - actual timing
        BSI <- IDX[i]            # baselines - index in data
        FLI <- IDX[j]            # follow-up - index in data
        SVB <- M[i]              # baselines - in-subject visit count
        SVF <- M[j]              # follow-up - in-subject visit count
        LSB <- BST - TOE         # lag since subject entering to baselines
        LBF <- FLT - BST         # lag since chosing baseline to follow-up
        ## ---------------------------- alignment --------------------------- --
        PND <- pnd[seq_len(which(LOS <= pnd)[1])]               # panel grid
        PNL <- max.col(-abs(outer(LBF, PND, `-`)), tie="first") # alignments
        DLY <- LBF - PND[PNL]                                   # delays
        PND <- PND[PNL]
        ## --------- pack up & keep the nearest follow up per-panel --------- --
        res <- data.frame(SID, BSI, FLI, BST, FLT, SVB, SVF, LSB, LBF,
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
    ## a single visit - a baseline algined to itself without delay
    tmp <- with(svs, {
        data.frame(SID, BSI=IDX, FLI=IDX,  BST=TOA, FLT=TOA, SVB=1, SVF=1,
                   LSB=0L, LBF=0L, PNL=1L, PND=0, DLY=0)
    })
    mat <- rbind(tmp, mat)
    ## -------------------------- pack up & return -------------------------- ##
    mat <- mat[with(mat, order(BSI, PNL)), ]
    stopifnot(unique(mat$BSI) == dat$IDX)
    stopifnot(unique(mat$SID) == unique(dat$SID))
    rownames(mat) <- with(mat, sprintf("B%sP%s", pad_nms(BSI), pad_nms(PNL)))
    mat
}

#' Extract panel mata-data in wide format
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
#' All metadata fields in a panel book returned by `panel_scan` can be extrated,
#' however, the most meanful fields may be the following
#' \describe{
#'   \item{BST}{time of assessments treated as baselines panels.}
#'   \item{FLT}{time of assessments aligned to follow-up panels.}
#'   \item{LSB}{lag since a subject entry to its baselines.}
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
#' @param field metadata field to returned by `panel_scan`.
#' @param ... the variables to be algned and extracted.
#' @param gap.value placeholder for gaps (default: NA)
#' @return A matrix rows = baselines, columns = panels * variables
#' @examples
#' ## derive and subset a panel book
#' pb1 <- panel_scan(ex1[["cid"]], ex1[["doa"]]) # per 3-month panel book
#' pb2 <- subset(pb1, PNL %in% c(1, 3, 5, 7, 9)) # per 6-month extraction
#' ## meta-data in wide-format - delays
#' dly <- panel_wide_meta(pb2, "DLY") # delays since scheduled panel visit
#' ## alignment in wide format - variables
#' tmp <- m6x <- panel_wide_data(pb2, ex1[, c("abc", "xyz")])
#' tmp[abs(dly) > 30] <- NA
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

#' Extract longitudinal data algined to panels in wide-format
#'
#' With a panel book build by `panel_scan` from subject IDs and assessment times
#' in a longitudinal data, extract variables into a wide-format panel matrix, so
#' each variable expands to multiple columns of observations aligned to the time
#' schedule of baseline and follow-up panels.
#'
#' In the output panel data matrix, the number of rows is the number of baseline
#' panels in the book, the number of columns is the number of supplied variables
#' in the longitudinal data times the number of panels. The row names are nature
#' row index in the longitudinal data; the column names are "{var}.{P0#}", where
#' "{var}" refers to longitudinal data variables, and "{P0#}" are 0-padded panel
#' numbers.
#'
#' @param pbook a panel book returned by `panel_scan`.
#' @param ... the variables to be algned and extracted.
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
#' If all baselines in the panel book is retained, the summary shoulbe be one to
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
    for(n in names(dat))  assign(n, dat[[n]])
    ## [SID, BSI, FLI, BST, FLT, SVB, SVF, LSB, LBF, PNL, PND, DLY]
    
    ## -------------- assessment (i..e, baselines) level stats -------------- ##
    GRP <- factor(dat[["BSI"]]) # group by baselines
    stt <- list(
        IDX = tapply(BSI, GRP, fst), # index in the original longitudinal data
        SID = tapply(SID, GRP, fst), # subject identifier
        TOA = tapply(BST, GRP, fst), # time of assessment, as a baseline panel
        LEB = tapply(LSB, GRP, fst), # lag since subject entry to the baseline
        NPL = tapply(PNL, GRP, len), # number of panels (baseline + follow-up)
        MPL = tapply(PNL, GRP, lst), # maximum panel number reached
        LOF = tapply(LBF, GRP, lst), # length of follow-up since the baseline
        LDL = tapply(DLY, GRP, mxm)) # largest delay of assessment alignment
    ## special treatment for R-Date
    if(inherits(BST, "Date")) {
        stt[["TOA"]] <- as.Date(stt[["TOA"]])
    }
    ## pack up
    stt <- as.data.frame(stt)
    stt
}
