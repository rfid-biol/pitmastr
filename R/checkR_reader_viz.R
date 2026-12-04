#' @title
#' Visualize system operation
#' 
#' @description
#' Provides a visual tool for evaluating reader functionality over time. You can supply the object returned from 'reader_check()', rc,
#' to the 'df' argument or nest 'reader_check()'. 'reader_viz()' returns a plot with each system as a panel, time on the x-axis, and the
#' count of test tag detections on the y-axis. Colors in the bar columns indicate if the system was working, defined in 'reader_check()'.
#' 
#' @param df Data frame containing test tag detections
#' @param sys.colname Column in dataframe storing system names
#' @export

#' @examples
#' \dontrun{
#' rv <- reader_viz(rc)
#' }
#' 
reader_viz <- function(df = rc, 
                       sys.colname = reader) {
  
  x <- df %>%
    tidyr::drop_na(date) #%>%
    #mutate(y.op = (ifelse(conf.op == 'yes', 0.25, 0.1)))
    
  
  p <- ggplot(data = subset(x)) +
    facet_wrap(vars({{sys.colname}}), scales = 'free') +
    geom_point(aes(x=date, y = as.factor(1), size = conf.op,
                   color = conf.op, shape = conf.op)) + #, size = 2) +
#    geom_point(aes(x=date, y = tt.count, color = conf.op, shape = conf.op), size = 2) +
    scale_color_manual(name = "System on", values = c("no" = "brown1","yes" = "navy")) +
    scale_shape_manual(values = c('X','|'), guide = 'none') +
    scale_size_manual(name = "", values = c(2,3), guide = 'none') +
      
    ylab("") +
    scale_x_date(name = "Date", date_labels =  "%m-%d-%Y", 
                 date_minor_breaks = '1 day') +
    scale_y_discrete() +
#    scale_y_continuous(limits = c(0,NA), expand = c(0,0)) +
    theme_classic() +
    theme(panel.grid = element_blank(),
          strip.text = element_text(face = 'bold', size = 10),
          #panel.border = element_blank(),
          axis.text.x = element_text(angle = 90),
          axis.text.y = element_blank(), axis.ticks.y = element_blank(),
          strip.background = element_blank(),
          legend.text = element_text(size=8),
          legend.title = element_text(size = 10))
  
  print(p)
  return(p)
}
