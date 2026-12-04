#' @title
#' AssemblR of individual-level biological data
#' 
#' @description
#' Helps merge biological data from individuals - such as that collected during capture (i.e., sample date) and 
#' formatted with 'format_m2()' - with detections (i.e., observations). 
#' 
#' Bio data and observations are integrated based on the 'pit_id' and the 
#' closest matching sample date that precedes the observation date. This date-based 
#' match particularly important if multiple sample dates for single individuals 
#' are expected. 
#' 
#' A column that calculates the difference between sample date and detection 
#' date is added to evaluate whether time-varying bio 
#' data are appropriately assigned to dates based on your study organism and design. 
#' 
#' You can also specify if you prefer unmatched PIT tag 
#' IDs (i.e, individuals that appear in observation data frame, x, but not in 
#' biological metadata, y) to be stored in separate data frame.
#' 
#' 'integrate_bio()' returns a list of up to two elements. 'sep_nomatch' argument 
#' defaults to FALSE and second element of list will be empty.
#' 
#' @param x Data frame element returned from 'workhorse()' that contains observations (i.e., 'Element 1 of pit_mastr')
#' @param y Data frame returned from 'format_m2()' that contains biological data
#' @param joiner Shared PIT tag ID column name in x and y 
#' @param sep_nomatch If 'TRUE', separates observations from x that do not have a match in y
#' @export
#' 
#' @examples
#' \dontrun{
#' working_pit <- integrate_ids(
#'   x, y, 
#'   joiner = 'pit_id',
#'   sep_nomatch = TRUE
#'   )
#' }
#' 
integrate_bio <- function(x, y = m2,
                          joiner = c(pit_id), 
                          sep_nomatch = FALSE){
  
  if (sep_nomatch == TRUE) {
    df <- inner_join(x, y, by = join_by({{joiner}}, 
                                        closest(date >= date.sampled))) %>%
      rename(date.detected = date)
    
    df2 <- anti_join(x, y, 
                     by = {{joiner}}
    ) %>%
      rename(site.detected = site,
             date.detected = date)
  }
  
  else {
    df <- left_join(x, y, by = {{joiner}}) %>%
      rename(site.detected = site,
             date.detected = date)
    df2 <- data.frame()
  }
  
  # #set date.tagged based on minimum sampling date
  # df <- df %>% 
  #   group_by(pit_id) %>%
  #   mutate(date.tagged = min(date.sampled)) %>%
  #   ungroup()
  
  if (nrow(df2)>0){
    z <- as.character(length(unique(df2$pit_id)))
    warning(paste(z, "PIT IDs found without match. See second element of list to review observations."), call. = FALSE)
  }
  
  return(list(df,df2))
}