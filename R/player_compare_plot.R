player_compare_plot <- function(data, player1, player2) {

  # Make sure the data has the columns we need
  required_cols <- c("Player", "PTS", "TRB", "AST", "TOV")
  if (!all(required_cols %in% colnames(data))) {   # <-- fixed %in%
    stop("Missing required columns: Player, PTS, TRB, AST, TOV")
  }

  # Small helper function to get average stats for one player
  get_avg <- function(player) {

    # Keep only rows for this player
    player_data <- data[data$Player == player, ]

    # Stop if the player isn't in the data
    if (nrow(player_data) == 0) {
      stop(paste("Player not found:", player))
    }

    # Return the average of each stat
    c(
      PTS = mean(player_data$PTS, na.rm = TRUE),
      TRB = mean(player_data$TRB, na.rm = TRUE),
      AST = mean(player_data$AST, na.rm = TRUE),
      TOV = mean(player_data$TOV, na.rm = TRUE)
    )
  }

  # Get stats for both players
  stats1 <- get_avg(player1)
  stats2 <- get_avg(player2)

  # Combine all 8 values into one vector
  all_values <- c(stats1, stats2)

  # Label each bar (PTS, TRB, AST, TOV repeated twice)
  names(all_values) <- rep(c("PTS", "TRB", "AST", "TOV"), 2)

  # Colors: first 4 bars = player1, last 4 = player2
  bar_colors <- c(rep("skyblue", 4), rep("orange", 4))

  # Make extra space at bottom for labels
  old_par <- par(mar = c(8, 4, 6, 2))
  on.exit(par(old_par))  # Reset after plot

  # Draw the barplot
  bp <- barplot(all_values,
                col = bar_colors,
                ylim = c(0, max(all_values) * 1.25),
                main = paste(player1, " vs ", player2),
                ylab = "Average per Game",
                xaxt = "n")  # Hide default x-axis

  # Add stat labels under each bar
  axis(1, at = bp, labels = names(all_values), las = 2)

  # Write both player names above their bars
  text(mean(bp[1:4]), par("usr")[4] * 0.96,
       labels = player1, col = "skyblue", font = 2, cex = 1.6, xpd = TRUE)

  text(mean(bp[5:8]), par("usr")[4] * 0.96,
       labels = player2, col = "orange", font = 2, cex = 1.6, xpd = TRUE)

  # Show exact values above each bar
  text(bp, all_values + max(all_values)*0.02,
       labels = round(all_values, 1), cex = 0.9)
}
