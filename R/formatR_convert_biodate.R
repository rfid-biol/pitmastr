#' @title
#' Biological date converter
#' 
#' @description
#' Assists with converting dates to reflect organisms' biological daily cycles if 
#' different from standard 24-hr calendar days. Dates (such as detection dates) that occur within a defined time
#' interval (hour1 to hour2) are reassigned to be the previous or next date with 'convert_bio()'.
#' 
#' This formatR uses the lubridate package. date.col and time.col arguments provided should be of a class compatible 
#' with the lubridate package.
#'  
#' @param date.col Column name with date to convert
#' @param time.col Column name with time
#' @param hour1 Hour that starts the time interval. Defaults to 0 (12AM)
#' @param hour2 Hour that ends the time interval. Defaults to 7 (7AM)
#' @param direction indicates if a day should be added or subtracted when the observation occurs within defined hour interval. Defaults to 'backward'.
#' @export
#' 
#' @examples
#' \dontrun{
#' df$biodate <- convert_biodate(
#'   date.col = df$date,
#'   time.col = df$time,
#'   hour1 = 0, hour2 = 7,
#'   direction = 'backward'
#'   )
#' }
#' 
convert_biodate <- function(date.col, time.col, # Macy, I think this requires a 'times' class object. Decide whether to try and format as that or give warning
                            hour1 = 0, hour2 = 7, 
                            direction = 'backward') {
  
  #if () MAKE THIS A CHECK FOR 'TIMES' OR OTHER LUBRIDATE COMPATIBLE FORMAT
  
  if(direction=='forward') {
    as.Date(ifelse(lubridate::hour(lubridate::hms(time.col))>=hour1 & 
                     lubridate::hour(lubridate::hms(time.col))<hour2,
                   {{date.col}}+1, {{date.col}}))
  }
  else {
    as.Date(ifelse(lubridate::hour(lubridate::hms(time.col))>=hour1 & 
                     lubridate::hour(lubridate::hms(time.col))<hour2, 
                   {{date.col}}-1, {{date.col}}))
  }
}