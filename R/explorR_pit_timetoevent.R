#' @title
#' Create time-to-event (e.g. survival) object
#' 
#' @description
#' Aids in building a time-to-event data frame object that is compatible with the `survival` package and can be used
#' for survival analyses. 
#' 
#' Following the pitmastR workflow, the default arguments use m1 (from `format_m1()`),
#' pw1 (from `integrate_bio()`), and rc (from `readr_check()`) to establish a sampling period and create a survival object. 
#' 
#' Sampling period is built using reader deployment dates (corrected by test tag checks of operation) 
#' and individual observation periods(tag date to current date. to accommodate discrepancies between the time a reader was 
#' functional. Days are the default time unit for study/observation periods.
#' 
#' @param x File with reader deployment dates; must contain 'start.date' and 'end.date' columns. 
#'  Defaults to 'm1'.
#' @param y Data frame storing observations (i.e., detections) in rows. 
#'  Defaults to pw1 from `integrate_bio()`.
#' @param z Data frame storing the test tag detections by system. 
#'  Defaults to rc from `readr_check()`.
#' @param sys.colname Column name with the ID of the system. Defaults to 'reader' as in `workhorse()` objects.
#' @param id.colname Name of column with the PIT tag IDs. Defaults to 'pit_id'
#' @param min.reads Minimum number of test tag detections needed for a system to be considered monitoring. 
#'  Defaults to 2 (i.e., two per day).
#' @param min.obs Minimum number of PIT tag observations required for an individual to be censored/non-event (i.e., alive). 
#'  Defaults to 1 (i.e., one per day).
#' @param obs.level Indicates if individual observation periods should be defined by 
#'  the reader- or system-level coverage
#' @export
#' 
#' @examples
#' \dontrun{
#' pit_tte <- pit_timetoevent(
#'   x = m1, y = pw1, z = rc,
#'   sys.colname = 'reader',
#'   id.colname = 'pit_id',
#'   min.reads = 2, 
#'   min.detects = 0
#'   )
#' }
#' 
pit_timetoevent <- function(x = m1, 
                            y = pw1, 
                            z = rc, 
                            sys.colname = 'reader',
                            id.colname = 'pit_id', 
                            min.reads = 2, 
                            min.obs = 1,
                            obs.level = 'reader') {
  
  # function for selecting columns
  col_sel <- function(a){
    across(tidyselect::all_of(a))
  }
  
  # create list of column names that will be needed
  xx <- c(id.colname, sys.colname,
          'start.date', 'end.date', 'date', 
          'date.tagged', 'date.sampled', 'site.sampled', 'site',
          'date.detected', 'date.obs')
  
  # create df of sample days (days when reader was operating)
  x %>%
    group_by(col_sel(xx[2:4])) %>%
    mutate(date = purrr::map2(start.date, 
                              end.date, 
                              seq, by = '1 day'), .keep = 'none') %>%
    tidyr::unnest(cols=c(date)) %>%
    ungroup() %>%
    select(-c(start.date,end.date)) -> all.dates
  
  # determine dates that reader was monitoring PIT tags based
  # on number of PIT tags 
  md <- left_join(all.dates, z, 
                    by = c(sys.colname, 'date')
                    ) %>%
    mutate(tt.count = ifelse(is.na(tt.count), 0, tt.count),
           conf.op = ifelse(tt.count==0, "no", conf.op)) %>%
    filter(conf.op == "yes"|tt.count>min.reads) %>%
    rename(date.obs = date)
  
  # create df of all possible dates an individual could be observed between 
  # capture date and study period (ie last dates readers were on)
  
  if (!obs.level %in% c("site", "reader")) {
    stop("'obs.level' must be either 'site' or 'reader'.",
         call. = FALSE)
  }
  
  # define grouping columns that determine max date a bat could be observed
  if (obs.level == "site") {
    yy <- xx[c(1,8)]
  } else {
    yy <- xx[c(1,2,8)]
  }

  # create all possible dates that an individual could be observed at a 
  # site (tagging date to max site-level monitoring date)  
    obs <- y %>%
      
      group_by(col_sel(yy)) %>%
      filter(!is.na(end.date)) %>%
      mutate(min.obs.date = date.tagged,
             max.obs.date = max(end.date, na.rm=TRUE)#,
             ) %>%
      arrange(date.sampled) %>%
      slice_head() %>%
      mutate(date.obs = purrr::map2(min.obs.date, 
                                    max.obs.date, 
                                    seq, by = '1 day'), .keep = 'none') %>%
      tidyr::unnest(cols = c(date.obs)) %>%
      mutate(date.detected=date.obs)
  
  # calculate the number of times an individual was detected by date
  # need number of times detected in a night to code event: FALSE = detected/censored, TRUE = not detected/dead
  zz <- xx[c(1, 2, 5, 6, 7, 8, 10, 11)] #id.colname, sys.colname, 'date', 'date.tagged')
  keep.cols <- c(zz[-3],
                 names(m2),
                 'site.sampled', 'reader', 'date.obs', 'date.detected')

  # create events df for the number of detections by individual, date and site
  ev <- y %>%
    group_by(col_sel(zz[c(1,2,6)])) %>%
    mutate(tot.dets = length(unique(.data$time)),
           date.obs = date.detected) %>%
    slice(1) %>%
    select(any_of(keep.cols), 
           #one_of(keep.cols), 
           tot.dets) #%>%
  
  
  # last, remove the dates readers were down (ie test tag dets under minimum) 
  # because no observation/follow-up occurred
  
  if (obs.level=='site') {
    vv <- zz[c(1,6,7,8)]
  }
  else {
    vv <- zz[c(1,2,6,7,8)]
  }
  
  dat <- left_join(obs, ev, by = vv) %>%
    mutate(tot.dets = ifelse(is.na(tot.dets), 0, tot.dets)) %>%
    tidyr::fill(names(ev), .direction='up') %>%
    ungroup() %>%
    
    semi_join(md, by = c('date.obs', sys.colname)) %>% #, #by = zz[2:3]
    group_by(col_sel(zz[1])) %>%
    arrange(date.detected) %>%
    mutate(time_since_tagdate = as.numeric(difftime(date.detected, date.tagged, 
                                                    units = 'days')),
           event = ifelse(tot.dets>=min.obs|date.detected==date.tagged, FALSE, TRUE),
           date.lastobs = if_else(lag(event)==FALSE,
                                  lag(date.detected),
                                  date.tagged)) %>%
    tidyr::fill(date.lastobs) %>%
    mutate(time_since_lastobs = ifelse(date.detected==date.tagged, 0, 
                                       as.numeric(difftime(date.detected, date.lastobs, 
                                                           units = 'days')))) %>%
    ungroup() %>%
    # group_by(col_sel(zz[c(1,5)])) %>%
    # arrange(date.detected) %>%
    # tidyr::fill(tidyselect::all_of(bio.cols), #zz[c(2,4)]
    #             .direction = 'down') %>%
    # ungroup() %>%
    select(-c(date.lastobs, date.obs))
  
  return(dat)
}