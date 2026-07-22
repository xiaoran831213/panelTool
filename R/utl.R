#' Fast row-combination of data frames without overhead
#'
#' @param lst List of data frames with identical structure
#' @return Combined data frame
#' @keywords internal
cmb_dfs <- function(lst) {
    x01 <- lst[[1]]           # data frame as an example
    nms <- names(x01)         # variable names
    cls <- sapply(x01, class) # variable types
    ## combine now
    cmb <- as.data.frame(
        lapply(seq_along(x01), function(j) {
            unlist(lapply(lst, `[[`, j), recursive=FALSE, use.names=FALSE)
        }),
        stringsAsFactors = FALSE, optional = TRUE, col.names=names(x01))
    ## restore date from integer
    for(i in which(cls == "Date")) {
        cmb[[i]] <- as.Date(cmb[[i]])
    }
    cmb
}

#' Left-pad names to fixed width
#'
#' @param nms Character vector of names
#' @param pad Padding character (default: "0")
#' @return Padded character vector
#' @keywords internal
pad_nms <- function(nms, pad="0") chartr(" ", pad, format(nms, width=2))

#' Infer panel names from an object
#'
#' @param M Number of panels
#' @param sfx Optional suffix vector
#' @param fmt Format string for panel names (default: "P%s")
#' @return Character vector of panel names
#' @keywords internal
psp_nms <- function(M, sfx=NULL, fmt="P%s") {
    ## name the columns as "P0#" by default first
    nms <- sprintf(fmt, pad_nms(seq_len(M)))
    ## use the suffix if provided
    m <- seq_len(min(length(sfx), M))
    nms[m] <- sfx[m]
    ## return
    nms
}
# LocalWords:  param nms cls lapply unlist lst stringsAsFactors chartr sfx fmt
# LocalWords:  psp sprintf
