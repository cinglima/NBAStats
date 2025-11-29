# Barplot of top N players by average efficiency
top_n_eff_plot <- function(data, n = 15) {

  # Check inputs
  required_cols <- c("Player","PTS","TRB","AST","TOV")
  if (!all(required_cols %in% colnames(data))) stop("Missing required columns")

  # Compute per-player averages using the same efficiency metric
  avg_eff <- tapply(data$PTS + data$TRB + data$AST - data$TOV,
                    data$Player, mean, na.rm = TRUE)

  # Sort decreasing and take top N
  top_players <- sort(avg_eff, decreasing = TRUE)[1:n]

  # Increase bottom margin so names are readable
  old_par <- par(mar=c(10,4,4,2))
  on.exit(par(old_par))  # reset after plotting

  # Set y axis limit a little higher for visual clarity
  max_y <- max(top_players) * 1.2

  # Create barplot
  barplot(top_players,
          main = paste("Top", n, "Players by Efficiency"),
          ylab = "Average Efficiency",
          names.arg = names(top_players),
          las = 2,         # rotate x axis labels
          col = "steelblue",
          ylim = c(0, max_y))
}
