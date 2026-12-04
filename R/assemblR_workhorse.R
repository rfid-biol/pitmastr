#' @title
#' Assemble PIT tag observations (i.e., detections)
#' 
#' @description
#' Automates compiling of PIT tag data. Searches all folders within the provided
#' directory, extracts all rows containing a time-stamped PIT tag detection, and assembles
#' the observations to a master data frame. 
#' 
#' You can provide a vectored list of test tag IDs 
#' or pattern unique to test tags IDs and test tag detections (that check the reader is 
#' on) and they will be stored in a separate data frame. If you expect duplicated PIT tag observations (i.e., any rows with 
#' exactly matched PIT tag ID, date, time) you can remove them with the 'remove.dup' argument.
#' 
#' Users should always differentiate test tag IDs from animal IDs if removing duplicate detections. 
#' If remove.dup = 'yes' and both test_* arguments are empty, test tag IDs that are the same across systems 
#' will be treated as duplicates.
#' 
#' This will work for systems programmed to use numeric hex-codes with PIT tag IDs. For alphanumeric codes, use workhorse_2.
#' 
#' @param directory Path to directory housing files saved from readers
#' @param string Pattern of shared characters in the folder names that house reader files
#' @param test_id.list Vector of test tag IDs
#' @param test_id.patt Pattern of characters in test tag IDs that distinguish them from animal IDs
#' @param remove.dup Remove or keep duplicate detections. Defaults to 'no' and every row is kept. If 'yes'
#' and no argument is provided for test_id.list or test_id.patt, test tag detections that are shared among
#' readers will be treated as duplicates and dropped.
#' @export
#' 
#' @examples
#' \dontrun{
#' pm <- workhorse(
#'   directory = '/Users/../RootDirectory',
#'   string="LOGGER",
#'   test_id.list = NULL,
#'   test_id.patt = NULL
#'   remove.dup = 'no'
#'   )
#' }
#'  
workhorse <- function(directory, 
                      string, 
                      test_id.list = NULL,
                      test_id.patt = NULL,
                      remove.dup = 'no'){

    if (missing(directory) | missing(string)) {
    stop("Missing required argument 'directory' and/or 'string'.")
      }
  
  d1 <- getwd()
  on.exit(setwd(d1), add = TRUE)
  
  d2 <- normalizePath(directory, mustWork = TRUE)

  setwd(d2)
  
  dirs <- list.dirs(
    path = d2,
    full.names = TRUE,
    recursive = TRUE
  )
  
  dirs <- dirs[grepl(string, dirs, fixed = TRUE)]

## Depredicated approach to pull in filepath
  # dirs <- list.dirs()
  # 
  # #use this function to get full file path name, so we can filter to desired directories (ie those containing reader files /'LOGGER_')
  # parent_prefix <- function(x, path = basename(normalizePath(".")), sep = ""){
  #   y = paste(getwd(), x, sep = sep)
  #   gsub("[.]","",y)
  # }
  # dirs = parent_prefix(dirs)
  
  # dirs = dirs[grep(string, dirs)]
  
  df <- data.frame()
  for (j in seq_along(dirs)){ #1:length(dirs)
    
    # create empty dataframe for storing observations from each directory
    df_cols <- c('date','time','pit_id','serial_num','path','source')
    all = data.frame(matrix(nrow=0, ncol = length(df_cols)))
    colnames(all) = df_cols

    setwd(dirs[j])
    
    log_files <- list.files(pattern = "\\.log")
    if (length(log_files)>0) {
      out1 <- data.frame()
      for (i in seq_along(log_files)) {
        
        eg <-readLines(log_files[i], warn=FALSE)
        serial_num <-  ifelse(length(grep("S/N: ", eg, value = TRUE))==0, 
                              '9999.9999', 
                              as.character(grep("S/N: ", eg, value = TRUE)))
        tmp<-as.data.frame(paste(grep("TAG: ", eg, value=TRUE),
                                 gsub("\\D.\\D", "", serial_num)#,
                                 #as.character(getwd()), sep = " "
                                 ))
        out1<-rbind(out1,tmp)
      }
      colnames(out1) <- 'xx'
      x1<-data.frame(date=stringr::str_extract(out1$xx, "[0-9]{2}/[0-9]{2}/[0-9]{4}"),
                     time=chron::chron(times=stringr::str_extract(out1$xx, "[0-9]{2}:[0-9]{2}:[0-9]{2}.[0-9]{2}")),
                     pit_id=stringr::str_extract(out1$xx, "\\d{3}[.]\\d{12}"),
                     serial_num = stringr::str_extract(out1$xx, "\\d{4}[.]\\d{4}"),
                     path = dirs[j],
                     #path = stringr::str_extract(out1$xx, getwd()),
                     source = ".log")
      all <- rbind(all, x1)
    }
    
    txt_files <- list.files(pattern = "\\.txt")
     if (length(txt_files)>0) {
      out2 <- data.frame()
      for (i in seq_along(txt_files)) {
        eg <-readLines(txt_files[i]) #this reads in and makes distinct lines for txt files
        tmp <- as.data.frame(paste(grep("\\d{3}[.]\\d{12}", eg, value=TRUE)#,
                                   #as.character(getwd(), sep =" ")
                                   ))
        out2<-rbind(out2,tmp)
      }
      colnames(out2)<-'xx'
      x2<-data.frame(date = stringr::str_extract(out2$xx, "^[0-9]{2}/[0-9]{2}/[0-9]{4}?"),
                     time=chron::chron(times=stringr::str_extract(out2$xx, "[0-9]{2}:[0-9]{2}:[0-9]{2}.[0-9]{2}")),
                     pit_id = stringr::str_extract(out2$xx, "\\d{3}[.]\\d{12}"),
                     serial_num = stringr::str_extract(out2$xx, "\\d{4}[.]\\d{4}|\\s(\\d{4})\\s"),
                     path = dirs[j],
                     #path = stringr::str_extract(out2$xx, stringr::fixed(getwd())),
                     source = ".txt") %>%
        mutate(serial_num = gsub(" ", "", .data$serial_num))
      all <- rbind(all, x2)
     }
    
    xlsx_files <- list.files(pattern = "\\.xlsx")
    if (length(xlsx_files)>0){
      out3 <- data.frame()
      for (i in seq_along(xlsx_files)) {
        eg <- readxl::read_excel(xlsx_files[i]) %>%
          select(-contains("Download")) %>%
          select(date = tidyselect::where(~any(grepl("^[0-9]{2}/[0-9]{2}/[0-9]{4}?", .))),
                 time = tidyselect::where(~any(grepl("[0-9]{2}:[0-9]{2}:[0-9]{2}.[0-9]{2}", .))),
                 pit_id = tidyselect::where(~any(grepl("\\d{3}[.]\\d{12}", .))),
                 serial_num = tidyselect::where(~any(grepl("^[a-zA-Z0-9]{4}$", .)))
                 ) %>%
          mutate(serial_num = ifelse('serial_num' %in% names(.), .data$serial_num, NA))
        out3<-rbind(out3, eg)
     }
      x3<-out3 %>%
        mutate(path = dirs[j],
               #path = getwd(),
               source = ".xlsx")
      x3$time <- chron::chron(times=gsub('.{1}$',"",x3$time))
      all <- rbind(all, x3)
    }
    
    # na.sn <- data.frame(unique(all$path[is.na(all$serial_num)])) %>%
    #   mutate(serial_num = sprintf("%09.4f", 0.9999+seq_along(1)))
    
    all <- all %>%
      mutate(#logger = str_split(path, "/")[[1]],
             serial_num = as.character(ifelse(nchar(serial_num)<=4,
                                              paste('9999.', serial_num, sep=""),
                                              serial_num)),
             date = as.Date(format(as.Date(date,"%m/%d/%Y"),"%Y-%m-%d")),
             part_sn = sub(".*\\.", "", serial_num)) %>%
      ungroup()
    
    df<-rbind(df,all)
    
  }

  # create column for logger name from file path
  df[!is.na(df$pit_id),] %>%
    mutate(logger = gsub(string, "", gsub(.Platform$file.sep,
                         "_",
                         substring(.data$path, nchar(d2) + 2),
                         fixed = TRUE))
           ) -> df
  
  #controls if/how test tag file gets written
  
  if (!is.null(test_id.list)) {
    t1 <- unique(df$pit_id[df$pit_id %in% test_id.list])
    df1 <- df[!(df$pit_id %in% t1), ]
    tt <- df[df$pit_id %in% t1, ]
    
  } else if (!is.null(test_id.patt)) {
    t1 <- unique(
      df$pit_id[
        stringr::str_detect(df$pit_id, test_id.patt)
      ]
    )
    
    df1 <- df[!(df$pit_id %in% t1), ]
    tt <- df[df$pit_id %in% t1, ]
    
  } else {
    df1 <- df
    tt <- df[0, ]
  }
  
## Predicated approach to handle test tag detections  
  # if (is.null(test_id.list) & is.null(test_id.patt)) {
  #   df1 <- df
  #   tt <- data.frame()
  # }
  # #written based on pattern provided
  # if (is.null(test_id.list) & !is.null(test_id.patt)) {
  #   t1 <- unique(df$pit_id[stringr::str_detect(df$pit_id, test_id.patt)])
  #   df1 <- df[!(df$pit_id %in% t1),]
  #   tt <- df[df$pit_id %in% t1,]
  # }
  # #written based on list provided in map.file1
  # else {
  #   df1 <- df[!(df$pit_id %in% test_id.list),]
  #   tt <- df[df$pit_id %in% test_id.list,]  
  # }
  
  #control whether duplicates get dropped
  if (remove.dup == 'no' | missing(remove.dup)) {
    df2 <- df1
    df3 <- data.frame()
  }
  if (remove.dup == 'yes') {
    df2 <- distinct(df1, lubridate::ymd(.data$date), lubridate::hms(.data$time), 
                       .data$pit_id, .keep_all = TRUE)
    df2 <- df2[,-((ncol(df2)-1):ncol(df2))]
    
    df3 <- setdiff(df1,df2)
  }

  # Build list of non-empty parent folders
  pf1 <- c(unique(df2$path), unique(tt$path), unique(df3$path)) 
  # Build list of empty parent folders
  pf0 <- dirs[!(dirs %in% pf1)]

  if (length(pf0) > 0) {
    message("-> No detections assembled from the following folders:")
    cat(pf0, sep = "\n")
  }
  
  if (nrow(tt)==0){
    message("-> Test tag IDs not found. To write separate file with test tags, provide vector of IDs or partial string unique to test tags.")
  }
  
  if (nrow(df3) > 0){
    num_rows = as.character(nrow(df3))
    message(paste("->", num_rows, "entries dropped as duplicates. See third element in workhorse list to review duplications."))
  }
  
  setwd(d1)
  return(list(df2, tt, df3))
  
}

