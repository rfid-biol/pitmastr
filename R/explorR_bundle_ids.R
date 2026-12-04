#' @title
#' Summarize data for individuals
#' 
#' @description
#' Assists with summarizing observations of by individual. You can supply
#' a list of grouping variables using concatenate to the 'obs.group' arguments.'bundle_ids()' provides a count of the unique observations in a defined unit of time. 
#' Time units are based on 'lubridate' arguments (i.e, year, month, weeks). To accommodate biological dates, use 
#' 'convert_biodate()' from formatR to reassign calendar dates.
#' 
#' @param x Data frame with observations (detections) by rows, preferably the object returned from 'workhorse()'
#' @param obs.groups List of columns by which observations will be grouped
#' @param obs.unit Time unit to summarize observations
#' @param id.colname Column name storing PIT tag IDs. Defaults to pit_id as formatted from assemblRs.
#' @param date.colname Column name storing dates
#' @export
#' 
#' @examples
#' \dontrun{
#' ids_weekly <- bundle_ids(
#'   x = pm2,
#'   obs.groups =  c(pit_id, site.detected),
#'   obs.unit = "weeks",
#'   date.colname = date
#'   )
#' }
#' 
bundle_ids <- function(x,
                       obs.groups, 
                       obs.unit = NULL, 
                       id.colname = pit_id,
                       date.colname
                       ) { 
  if (is.null(obs.unit) | missing(obs.unit)){
    
    y = x %>%
      group_by({{id.colname}}, across({{obs.groups}})) %>%
      summarise(n.days = length(unique({{date.colname}})))
    
  }
  if (!is.null(obs.unit) | !missing(obs.unit)) {
    if (obs.unit == "weeks") {
      y = x %>%
        group_by({{id.colname}}, across({{obs.groups}}), lubridate::year({{date.colname}}), lubridate::month({{date.colname}}), lubridate::week({{date.colname}})) %>%
        summarise(n.days = length(unique({{date.colname}})))
      return(y)
    }
    if (obs.unit == "months") {
      y = x %>%
        group_by({{id.colname}}, across({{obs.groups}}), lubridate::year({{date.colname}}), lubridate::month({{date.colname}})) %>%
        summarise(n.days = length(unique({{date.colname}})))
    }
    if (obs.unit == "years") {
      y = x %>%
        group_by({{id.colname}}, across({{obs.groups}}), year({{date.colname}})) %>%
        summarise(n.days = length(unique({{date.colname}})))
    }
  }
  return(y)
}


