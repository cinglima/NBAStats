# Calculate average NBA efficiency per player
# Efficiency = Points + Rebounds + Assists - Turnovers (per game)
player_eff <- function(data, player_name = NULL) {

  # Make sure input is a data frame
  if (!is.data.frame(data)) stop("Data must be a data frame")

  # Required columns
  required_cols <- c("Player","PTS","TRB","AST","TOV")
  if (!all(required_cols %in% colnames(data))) stop("Missing required columns")

  # If specific player is requested
  if (!is.null(player_name)) {
    data <- data[data$Player == player_name, ]
    if (nrow(data) == 0) {
      message("Player not found")
      return(NA)
    }
  }

  # Calculate average efficiency per player
  avg_eff <- tapply(data$PTS + data$TRB + data$AST - data$TOV, data$Player, mean, na.rm = TRUE)

  # If single player, return number
  if (!is.null(player_name)) return(avg_eff[player_name])

  # Return named vector for all players
  return(avg_eff)
}


