#' @title
#' Summarize data by groups
#' 
#' @description
#' Assists with summarizing the number of individuals observed over user-defined time intervals. You can supply
#' a concatenate list, c(), of grouping variables to the 'obs.group' argument and the function provides a 
#' count of the number of unique individuals that were detected in each. 
#' 
#' Time units are based on 'lubridate' arguments (i.e, year, month, weeks). To accommodate biological dates, you can 
#' use `convert_biodate()` from formatR to reassign calendar dates prior to bundling. If no observation unit of time 
#' is provided, summaries will group by 'date.colname'.
#' 
#' @param x Data frame with observations (detections) by rows, preferably the object returned from `workhorse()`
#' @param obs.groups List of columns by which observations will be grouped
#' @param obs.unit Time unit to summarize observations
#' @param id.colname Column name storing PIT tag IDs
#' @param date.colname Column name storing dates
#' @export
#' 
#' @examples
#' \dontrun{
#' grps_weekly <- bundle_grps(
#'   x = pm2,
#'   obs.groups =  c(sex,site.detected),
#'   obs.unit = "weeks",
#'   date.colname = date,
#'   id.colname = pit_id
#'   )
#' }
#' 
bundle_grps <- function(x, 
                       obs.groups = c(), 
                       obs.unit = NULL, 
                       id.colname,
                       date.colname) {
  
  if (is.null(obs.unit) | missing(obs.unit)) {
    y = x %>%
      group_by(across({{obs.groups}}), {{date.colname}}) %>%
      summarise(n.inds = length(unique({{id.colname}})))
  }
  if (!is.null(obs.unit) | !missing(obs.unit)) {
    if (obs.unit == "weeks") {
      y = x %>%
        group_by(across({{obs.groups}}), lubridate::year({{date.colname}}), lubridate::month({{date.colname}}), lubridate::week({{date.colname}})) %>%
        summarise(n.inds = length(unique({{id.colname}}))) 
      return(y)
    }
    if (obs.unit == "months") {
      y = x %>%
        group_by(across({{obs.groups}}), lubridate::year({{date.colname}}), lubridate::month({{date.colname}})) %>%
        summarise(n.inds = length(unique({{id.colname}})))
    }
    if (obs.unit == "years") {
      y = x %>%
        group_by(across({{obs.groups}}), year({{date.colname}})) %>%
        summarise(n.inds = length(unique({{id.colname}})))
    }
  }
  return(y)
}