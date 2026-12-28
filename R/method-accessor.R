##' @method [[ aplot
##' @export
`[[.aplot` <- function(x, i){
    if (is.numeric(i) && length(i) == 1L && !is.na(i)) {
       return(x$plotlist[[as.integer(i)]])
    }
    NextMethod()
}

##' @method [ aplot
##' @export
`[.aplot` <- function(x, i, j, ...){
    if (is.numeric(i) && is.numeric(j) &&
        length(i) == 1L && length(j) == 1L &&
        !is.na(i) && !is.na(j)) {
       idx <- x$layout[as.integer(i), as.integer(j)]
       if (is.na(idx)) {
           return(NULL)
       }
       return(x[[idx]])
    }
    NextMethod()
}

##' @method [[<- aplot
##' @export
`[[<-.aplot` <- function(x, i, value){
    if (is.numeric(i) && length(i) == 1L && !is.na(i)) {
       if (!.is_ggplot(value)) {
           stop('The value should be a ggplot object.')
       }

       x$plotlist[[as.integer(i)]] <- value
       return(x)
    }
    x <- NextMethod(value)
    return(x)
}


##' @method [<- aplot
##' @export
`[<-.aplot` <- function(x, i, j, value){
    if (is.numeric(i) && is.numeric(j) &&
        length(i) == 1L && length(j) == 1L &&
        !is.na(i) && !is.na(j)) {
       if (!.is_ggplot(value)) {
           stop('The value should be a ggplot object.')
       } else if (is.na(x$layout[as.integer(i), as.integer(j)])) {
           stop(paste0('The subplot which local in row ', i,
                       ' and col ', j,
                       ' is NULL, it can not be replaced.'))
       }
       x[[x$layout[as.integer(i), as.integer(j)]]] <- value
       return(x)
    }
    x <- NextMethod(value)
    return(x)
}
