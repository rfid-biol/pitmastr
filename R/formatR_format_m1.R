#' @title
#' First map file (m1) formatR
#' 
#' @description
#' Formats the first map file that contains the names, deployment dates, and 
#' serial numbers of each reader. Returns a new data frame that can be merged 
#' with objects returned from 'workhorse()' and called in to explorRs and system_checkRs functions.
#' 
#' @param path.csv Path to map1 file location
#' @param date1 Column name with reader start dates
#' @param date2 Column name with reader end dates
#' @export
#' 
#' @examples
#' \dontrun{
#' m1 <- format_m1(
#'   path.csv = "/Users/../RootDirectory/sn_map.csv",
#'   date1 = start,
#'   date2 = end
#'   )
#' }
#' 
format_m1 <-function(path.csv, 
                     date1, 
                     date2) {
  date.formats = c("ymd","mdy","mdY")
  x <- data.frame(lapply(read.csv(path.csv),as.character)) %>%
    rename(start.date = {{date1}},
           end.date = {{date2}}) %>%

    mutate(start.date = lubridate::parse_date_time(.data$start.date, date.formats),
           end.date = lubridate::parse_date_time(.data$end.date, date.formats),
           end.date = tidyr::replace_na(.data$end.date, lubridate::parse_date_time(Sys.Date(), date.formats)),
           serial_num = ifelse(nchar(.data$serial_num)<=4, 
                               paste('9999.', .data$serial_num, sep=""), .data$serial_num),
           
           #fill in missing serial_nums with default values starting at 1
           serial_num = ifelse(is.na(.data$serial_num),
                               sprintf("%09.4f", seq_along(.data$serial_num[is.na(.data$serial_num)])),
                               format(as.numeric(.data$serial_num), nsmall = 4)),
           part_sn = sub(".*\\.", "", .data$serial_num))
  return(x)
}
