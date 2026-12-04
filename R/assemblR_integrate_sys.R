#' @title
#' AssemblR of system-level metadata
#' 
#' @description
#' Helps merge system-level data formatted by 'format_m1()' with assembled detections (i.e., observations)
#' from 'workhorse()'. System data and detections are integrated based on the partial serial 
#' number and deployment dates of the reader. 
#' 
#' If the list of elements from 'workhorse()' is 
#' provided as x, the system data will be merged to each element.
#' 
#' @param x List of elements returned from 'workhorse()' that contain detections
#' @param y Data frame that contains system-level metadata (site name, deployment dates, etc.)
#' @export
#' 
#' @examples
#' \dontrun{
#' df <- integrate_sys(x = pit_mastr, y=m1)
#' }
#' 
integrate_sys <- function(x, y = m1){
  
  for (i in 1:length(x)){
    
    if (!is.null(x[[i]])) { # MACY, TEST THIS AS A SOL'N FOR LEFT_JOIN BUG!
      z <- x[[i]] %>%
        left_join(y, by = join_by(part_sn,
                                  between(date, start.date, end.date)),
                  na_matches = 'never'
        ) %>%
        rename(serial_num = serial_num.x,
               serial_num.m1 = serial_num.y,
               #reader.m1 = reader
        )
      x[[i]] <- z  
    }
    
  }
  return(x)
}