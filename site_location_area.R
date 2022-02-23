##### site area #####
library(readxl)
plot_dimensions <- read_excel("plot_dimensions.xlsx", 
                              col_types = c("text", "text", "skip", 
                                            "skip", "skip", "skip", "skip", "numeric"))
head(plot_dimensions) 



