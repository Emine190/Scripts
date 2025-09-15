
#The structure of the data needed to make this plot assuming that it is read in as meqtl_data
#plot_data <- meqtl_data %>%
  # Filter to keep only the data from a specific chromosome
#  filter(SNP_Chromosome == 1) %>%
 # select(
  #  snp_id = SNP, 
   # snp_pos = SNP_Position, 
    #bin_id = gene, 
  #  p_value = `p.value`, 
  #  bin_start = Bin_Start, 
  #  bin_end = Bin_End
  #) %>%
  # Calculate the -log10 of the p-value for plotting on the y-axis.
 # mutate(neg_log10_p = -log10(p_value))
#

#to run the function just use this 
# --- SECTION 4: Run the Plotting Function ---
#plot_snp_bin_associations(plot_data)


# --- SECTION 3: Plotting Function ---
# This function generates the custom visualization.
# It requires a single data frame with SNP and bin information.

plot_snp_bin_associations <- function(data) {
  
  # Set a base height for the chromosome line
  chr_y_pos <- 0
  
  # Calculate the maximum p-value to set the upper limit of the y-axis
  y_max <- max(data$neg_log10_p, na.rm = TRUE) * 1.1
  
  # Find the number of unique bins to determine their vertical position
  num_bins <- length(unique(data$bin_id))
  
  # Plot using ggplot2
  p <- ggplot(data) +
    
    # Draw the horizontal line for the chromosome
    geom_hline(yintercept = chr_y_pos, color = "darkgray", size = 1) +
    
    # Plot the SNPs as points
    geom_point(aes(x = snp_pos, y = neg_log10_p), 
               size = 3, 
               shape = 21,
               fill = "blue",
               color = "black") +
    
    # Add the connecting lines from each SNP to its correlated bin.
    # The color of the line represents the p-value.
    geom_segment(aes(x = snp_pos, y = neg_log10_p,
                     xend = bin_start + (bin_end - bin_start)/2,
                     yend = chr_y_pos,
                     color = p_value),
                 size = 1.2) +
    
    # Add labels for the bin locations on the chromosome line
    geom_text(aes(x = bin_start + (bin_end - bin_start)/2,
                  y = chr_y_pos,
                  label = sub(".*:", "", bin_id)),
              vjust = 1.5,
              size = 3) +
    
    # Use a continuous color scale for the p-values
    scale_color_viridis_c(trans = "reverse", name = "P-value") +
    
    # Set plot labels and titles
    labs(
      title = "SNP-Bin Association Plot",
      subtitle = "Connecting SNPs to Their Correlated Genomic Bins",
      x = "Genomic Position",
      y = "-log10(P-value)"
    ) +
    
    # Apply a clean theme and adjust axis limits for a better view
    theme_minimal() +
    theme(
      panel.grid.major.x = element_blank(),
      panel.grid.minor.x = element_blank(),
      legend.position = "right",
      axis.line.y = element_line(color = "black"),
      axis.title.y = element_text(vjust = 2)
    ) +
    
    # Set the y-axis limits to prevent the plot from being cut off
    coord_cartesian(ylim = c(-5, y_max))
  
  # Return the plot object
  return(p)
}
