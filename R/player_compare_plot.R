player_compare_plot <- function(data, player1, player2) {

  # Make sure the data has the columns we need
  required_cols <- c("Player", "PTS", "TRB", "AST", "TOV")
  if (!all(required_cols %in% colnames(data))) {
    stop("Missing required columns: Player, PTS, TRB, AST, TOV")
  }

  # Calculate average stats for one player
  get_avg <- function(player) {
    player_data <- data[data$Player == player, ]          # Get only this player's rows
    if (nrow(player_data) == 0) stop(paste("Player not found:", player))

    c(
      PTS = mean(player_data$PTS, na.rm = TRUE),          # Average pts
      TRB = mean(player_data$TRB, na.rm = TRUE),          # Average rebounds
      AST = mean(player_data$AST, na.rm = TRUE),          # Average assits
      TOV = mean(player_data$TOV, na.rm = TRUE)           # Average turnovers
    )
  }

  # Get stats for both players
  stats1 <- get_avg(player1)      # Player 1 averages
  stats2 <- get_avg(player2)      # Player 2 averages

  # Combine all 8 values into one vector
  all_values <- c(stats1, stats2)
  names(all_values) <- rep(c("PTS", "TRB", "AST", "TOV"), 2)  # Repeat labels

  # Set colors, first 4 bars = player1, last 4 = player2
  bar_colors <- c(rep("skyblue", 4), rep("orange", 4))

  # Make space at the bottom so labels don't get cut off
  old_par <- par(mar = c(8, 4, 6, 2))   # Bigger bottom margin
  on.exit(par(old_par))                 # Reset when function ends

  # Draw the bars
  bp <- barplot(all_values,
                col = bar_colors,                    # Color each group
                ylim = c(0, max(all_values) * 1.25),
                main = paste(player1, " vs ", player2),
                ylab = "Average per Game",
                xaxt = "n")

  # Add x axis labels: PTS, TRB, AST, TOV under each bar
  axis(1, at = bp, labels = names(all_values), las = 2, cex.axis = 1)

  # Write player names big on top of their bar groups
  text(mean(bp[1:4]), par("usr")[4] * 0.96,
       labels = player1, col = "skyblue", font = 2, cex = 1.6, xpd = TRUE)
  text(mean(bp[5:8]), par("usr")[4] * 0.96,
       labels = player2, col = "orange",   font = 2, cex = 1.6, xpd = TRUE)

  # Show exact numbers on top of each bar
  text(bp, all_values + max(all_values)*0.02,
       labels = round(all_values, 1), cex = 0.9)
}

