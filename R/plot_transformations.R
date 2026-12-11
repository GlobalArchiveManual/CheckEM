#' Plot Basic Transformations of Predictor Variables for GAM Modelling
#'
#' This function generates diagnostic plots to visualise the distribution of predictor variables 
#' and the effects of basic transformations (square root and log transformations) on these variables. 
#' It creates scatter plots and histograms for the raw, square root, and log-transformed data. 
#' The function is useful for exploring the suitability of different transformations before 
#' fitting a Generalized Additive Model (GAM).
#' 
#' @param pred.vars A character vector of predictor variable names to be plotted.
#' @param dat A data frame containing the predictor variables and a grouping variable, 
#' either 'opcode' or 'sample', which is used for the scatter plots.
#' @param save Boolean. If you want to save the plots in addition to printing them. Creates the directory ./plots if it does not already exist.
#'
#' @return The function generates and prints diagnostic plots but does not return a value.
#' @export
#' @import ggplot2 dplyr
#'
#' @examples
#' \dontrun{
#' # Assuming 'dat' is a data frame containing the predictor variables and 'opcode' or 'sample' column
#' plot_transformations(pred.vars = c("var1", "var2"), dat = dat)
#' }

plot_transformations <- function(pred.vars, dat, save = FALSE) {
  
  for (i in pred.vars) {
    
    # Flip values if all non-NA values are negative
    if (any(!is.na(dat[[i]])) && all(dat[[i]][!is.na(dat[[i]])] < 0)) {
      dat[[i]] <- -dat[[i]]
      message("Flipped negative values for: ", i)
    }
    
    if (sum(str_count(names(dat), "opcode")) == 1) {
      
      # Raw data plots
      point <- ggplot2::ggplot(data = dat) + 
        geom_point(aes(x = opcode, y = .data[[i]]), fill = NA, colour = "black", shape = 1) +
        labs(x = "", y = i) +
        theme_classic() +
        theme(axis.text.x = element_blank())
      hist <- ggplot(data = dat) +
        geom_histogram(aes(x = .data[[i]]), fill = NA, colour = "black") +
        labs(x = i) +
        theme_classic()
      
      # Square root transformation
      point.sqrt <- ggplot2::ggplot(data = dat) + 
        geom_point(aes(x = opcode, y = sqrt(.data[[i]])), fill = NA, colour = "black", shape = 1) +
        labs(x = "", y = paste0("sqrt(", i, ")")) +
        theme_classic() +
        theme(axis.text.x = element_blank())
      hist.sqrt <- ggplot(data = dat) +
        geom_histogram(aes(x = sqrt(.data[[i]])), fill = NA, colour = "black") +
        labs(x = paste0("sqrt(", i, ")")) +
        theme_classic()
      
      # Log transformation (x + 1)
      point.log <- ggplot2::ggplot(data = dat) + 
        geom_point(aes(x = opcode, y = log(.data[[i]] + 1)), fill = NA, colour = "black", shape = 1) +
        labs(x = "", y = paste0("log(", i, ")")) +
        theme_classic()+
        theme(axis.text.x = element_blank())
      hist.log <- ggplot(data = dat) +
        geom_histogram(aes(x = log(.data[[i]] + 1)), fill = NA, colour = "black") +
        labs(x = paste0("log(", i, ")")) +
        theme_classic() 
      
      # Print combined plots
      print((point + hist)/(point.sqrt + hist.sqrt)/(point.log + hist.log))
    }
    
    else if (sum(str_count(names(dat), "sample")) == 1) {
      
      # Raw data plots
      point <- ggplot2::ggplot(data = dat) + 
        geom_point(aes(x = sample, y = .data[[i]]), fill = NA, colour = "black", shape = 1) +
        labs(x = "", y = i) +
        theme_classic() +
        theme(axis.text.x = element_blank())
      hist <- ggplot(data = dat) +
        geom_histogram(aes(x = .data[[i]]), fill = NA, colour = "black") +
        labs(x = i) +
        theme_classic()
      
      # Square root transformation
      point.sqrt <- ggplot2::ggplot(data = dat) + 
        geom_point(aes(x = sample, y = sqrt(.data[[i]])), fill = NA, colour = "black", shape = 1) +
        labs(x = "", y = paste0("sqrt(", i, ")")) +
        theme_classic() +
        theme(axis.text.x = element_blank())
      hist.sqrt <- ggplot(data = dat) +
        geom_histogram(aes(x = sqrt(.data[[i]])), fill = NA, colour = "black") +
        labs(x = paste0("sqrt(", i, ")")) +
        theme_classic()
      
      # Log transformation (x + 1)
      point.log <- ggplot2::ggplot(data = dat) + 
        geom_point(aes(x = sample, y = log(.data[[i]] + 1)), fill = NA, colour = "black", shape = 1) +
        labs(x = "", y = paste0("log(", i, ")")) +
        theme_classic()+
        theme(axis.text.x = element_blank())
      hist.log <- ggplot(data = dat) +
        geom_histogram(aes(x = log(.data[[i]] + 1)), fill = NA, colour = "black") +
        labs(x = paste0("log(", i, ")")) +
        theme_classic() 
      
      # Print combined plots
      p <- (point + hist)/(point.sqrt + hist.sqrt)/(point.log + hist.log)
      
      print(p)
      
      if (save == TRUE) {
        dir.create("plots", showWarnings = FALSE, recursive = TRUE)
        
        ggsave(filename = file.path("plots", paste(i, "transformations.png", sep = "_")), 
               height = 6, width = 8, plot = p,
               dpi = 300, bg = "white")
      }
    }
  }
}