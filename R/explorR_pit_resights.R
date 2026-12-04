#' @title 
#' Re-sight summary function
#' 
#' @description
#' Assists with constructing a summary dataframe of the fraction of tagged individuals that are 're-sighted'
#' over years.
#' 
#' @param x name of data frame with fill list of tagged individuals 
#' @param y name of data frame with individual detections (i.e, observations)
#' @param bio.cols concatenated list of grouping column names
#' @param tag_date.col name of column  in x and y storing information on tag year. This can be a column with Date class or user-created year, month, etc
#' @param obs_date.col name of column in y storing information on observation year. This can be a column with Date class or a user-created year, month, etc
#' @param is.date indicate if the tag_date.col and obs_date.col are date classes. If yes, 'pit_resights()' extracts 
#' year using 'lubridate' package. If 'no', such as if a non-Date column or time unit is preferred, 'pit_resights()' will 
#' treat them as integer class. Defaults to 'yes' as expected from pitmastr-built objects.
#' @export
#' 
#' @examples
#' \dontrun{
#' resight <- pit_resights(
#'   x = ,
#'   y = ,
#'   bio.cols = ,
#'   tag_date.col,
#'   obs_date.col,
#'   is.date = 'yes'
#'   )
#'  }
#'   
pit_resights <- function(x, y, 
                         bio.cols, 
                         tag_date.col, obs_date.col, 
                         is.date = 'yes'){
  
  col_sel <- function(a){
    across(tidyselect::all_of(a))
  }
  
  xcols <- c(bio.cols, 'tagyear')
  ycols <- c(bio.cols, 'tagyear','obsyear')
  
  if (is.date=='yes') {
    
    x %>% mutate(tagyear = lubridate::year(lubridate::ymd({{tag_date.col}}))) %>%
      group_by(col_sel(xcols)) %>%
      summarise(n.inds = length(unique(pit_id))) -> x1
    
    y %>% mutate(tagyear = lubridate::year(lubridate::ymd({{tag_date.col}})),
                 obsyear = lubridate::year(lubridate::ymd({{obs_date.col}}))) %>%
      group_by(col_sel(ycols)) %>%
      summarise(n.obs = length(unique(pit_id))) -> y1
  }
  if (is.date=='no') {
    
    x %>% mutate(tagyear = as.integer({{tag_date.col}})) %>%
      group_by(col_sel(xcols)) %>%
      summarise(n.inds = length(unique(pit_id))) -> x1
    
    y %>% mutate(tagyear = as.integer({{tag_date.col}}),
                 obsyear = as.integer({{obs_date.col}})) %>%
      group_by(col_sel(ycols)) %>%
      summarise(n.obs = length(unique(pit_id))) -> y1
  }
  
  xy <- left_join(x1, y1, 
                  by = xcols) %>%
    mutate(yr_since_tag = obsyear-tagyear,
           perc.resight = (n.obs/n.inds)*100)
  return(xy)
  
}
