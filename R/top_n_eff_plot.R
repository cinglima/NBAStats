# Create a barplot of the top N players by average NBA efficiency
# Efficiency = (Points + Rebounds + Assists - Turnovers) per game, averaged over the season

top_n_eff_plot <- function(data, n = 15) {

  # Make sure the dataset has all the columns needed for the calc
  # Stops the function early with a clear message if something is missing
  required_cols <- c("Player", "PTS", "TRB", "AST", "TOV")
  if (!all(required_cols %in% colnames(data))) {
    stop("Missing required columns – need: Player, PTS, TRB, AST, TOV")
  }

  # Calculate average efficiency for every player using the same formula as before
  # Using tapply so we get one average per player, ignoring any missing values
  avg_eff <- tapply(data$PTS + data$TRB + data$AST - data$TOV,
                    data$Player, mean, na.rm = TRUE)

  # Sort players from highest to lowest efficiency and keep only the top n
  # Makes sure the barplot shows the best performers first
  top_players <- sort(avg_eff, decreasing = TRUE)[1:n]

  # Give more space at the bottom of the plot so long player names don't get cut off
  # Save the old settings and restore them later so we don't mess up other plots
  old_par <- par(mar = c(10, 4, 4, 2))   # bottom margin = 10 lines
  on.exit(par(old_par))                  # automatically reset when function ends

  # Make the y axis go a bit higher than the tallest bar so the top isn't cramped
  max_y <- max(top_players) * 1.2

  # Draw the barplot
  barplot(top_players,
          main = paste("Top", n, "Players by Average Efficiency"),
          ylab = "Average Efficiency per Game",
          names.arg = names(top_players),   # player names under each bar
          las = 2,                          # turn player names vertically so they fit
          col = "steelblue",                # nice color for the bars
          ylim = c(0, max_y))               # better spacing at the top
}
