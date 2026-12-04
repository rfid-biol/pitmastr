#' @title
#' Check system operation
#' 
#' @description
#' Provides a summary of daily test tag detections to determine if the system was working as expected. You can adjust the minimum number
#' of test tag detections based on the study purpose or design. For example, if hourly activity is of interest, you may want to increase the
#' the minimum number of test tag detections, indicating more consistent sampling coverage throughout a day. In general, more discrete time
#' units will require more frequent operation checks. 
#' 
#' 'reader_check()' returns a data frame with test tag detections counted for each system and date. A column classifying
#' whether a reader was on or not is added.
#' 
#' @param x Dataframe with all test tag detections
#' @param sys.colname Name of the column storing system (i.e., reader) names. This column will be used as 
#'  a grouping variable for test tag detections.
#' @param date1 Column name storing dates
#' @param min.reads Minimum number of test tag detections required for a system to be considered operating. 
#'  Defaults to 2.
#' @export

#' @examples
#' \dontrun{
#' rc <- reader_check(
#'   x = pit_mastr[2],
#'   sys.colname = 'logger',
#'   date1 = date.detected,
#'   min.reads = 2
#'   )
#' }
#' 
reader_check <- function(x, sys.colname, 
                        date1, min.reads = 2){

  # Expand 'x' to include all 'expected' days of operation (like done in survival f(x))
  z <- x %>%
    tidyr::drop_na({{sys.colname}}) %>%
    group_by({{sys.colname}}, {{date1}}) %>%
    summarise(tt.count = length(unique(time))) %>%
    ungroup() %>%
    mutate(conf.op = ifelse(tt.count>=min.reads, "yes", "no"))

  z1 <- x %>% 
    group_by({{sys.colname}}) %>%
    summarise(mindate = min({{date1}}, na.rm = TRUE),
              maxdate = max({{date1}}, na.rm = TRUE)) %>%
    select({{sys.colname}}, mindate, maxdate) %>%
    group_by({{sys.colname}}) %>%
    mutate(date = purrr::map2(mindate,
                              maxdate,
                              seq, by = '1 day'), .keep = 'none') %>%
    tidyr::unnest(cols=c(date)) %>%
    ungroup()

  rc <- left_join(z1, z) %>%
    mutate(tt.count = ifelse(is.na(tt.count), 0, tt.count),
           conf.op = ifelse(is.na(conf.op), "no", conf.op))
  
  return(rc)
}