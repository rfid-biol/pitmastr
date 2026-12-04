#' @title
#' Second map file (m2) formatR
#' 
#' @description
#' Formats the second map file containing the biological data associated with PIT Tag IDs and returns a 
#' new data frame object compatible with objects from assemblR functions, such 'workhorse()'. 
#'  
#' @param path.csv Path to map2 file location
#' @param date1 Column name for sample dates. Note: Sample dates can be used to link biological data 
#' to the closest detection dates that follows sampling in 'integrate_bio()'
#' @param id.colname Column name for PIT tag IDs
#' @param keep.cols Optional list of column names to retain from map2 file. Defaults to all columns.
#' @export
#'
#' @examples 
#' \dontrun{
#' m2 <- format_m2(
#'   path.csv = "/Users/../RootDirectory/sn_map.csv",
#'   date1 = date,
#'   id.colname = pit_id,
#'   keep.cols = c(sex, species, age, mass, site)
#'   )
#' }
#' 
format_m2 <- function(path.csv,
                      date1,
                      id.colname,
                      keep.cols = c()) {
  
  # Make sure required arguments are provided
  required.args <- c("path.csv", "date1", "id.colname")
  
  for (arg in required.args) {
    if (eval(substitute(missing(x), list(x = as.name(arg))))){
      stop(paste0("Please provide '", arg, "'."), call. = FALSE)
    }
  }
  
  date.formats <- c("ymd","mdy","mdY")
  
  #keepers <- expr({{keep.cols}}) #predicated
  
  x <- data.frame(read.csv(path.csv))
  
  # If keep.cols is missing, retain all columns
  if (missing(keep.cols)) {
    keepers <- rlang::expr(everything())
  } else {
    keepers <- rlang::enquo(keep.cols)
  }
  
  y <- x %>%
    select({{date1}}, {{id.colname}}, !!keepers) %>%
    filter(!is.na({{id.colname}})&{{id.colname}}!="") %>% #filter out empty rows in id column
    rename(date.sampled := {{date1}},
           site.sampled = site) %>%
    mutate(date.sampled = lubridate::parse_date_time(.data$date.sampled, date.formats)) %>%
    group_by({{id.colname}}) %>%
    arrange(.data$date.sampled) %>%
    mutate(samp.event = as.integer(rank(.data$date.sampled)),
           date.tagged = min(date.sampled)) %>% #   #set date.tagged based on minimum sampling date
    ungroup() #%>%
  
  return(y)
}
