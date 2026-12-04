#' @title
#' Partial date converter
#' 
#' @description
#' Assists with converting calendar dates to partial dates as continuous variable. 'convert_pdate()'
#' takes a vector and calculates the decimal date as the day divided by 31. You can also use 'month0'
#' argument to begin the year at a non-standard month.
#' 
#' @param x Vector containing dates
#' @param month0 Month to start the biological year. If missing, months start based on standard calendar dates (January = month0).
#' @export
#' 
#' @examples
#' \dontrun{
#' df$pdate <- convert_pdate(
#'   x = df$date,
#'   month0 = 7
#'   )
#' }
#' 
convert_pdate <- function(x, month0 = 7) {
  y=reshape2::colsplit(x, "-",c("Y","m","d"))
  pd=(y$d/31)
  x=pd+y$m
  
  if (!missing(month0)) {
    ifelse(x<month0, x+12, x)
  }
}