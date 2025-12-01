# Calculate average NBA player efficiency per game
# Formula: (Points + Rebounds + Assists - Turnovers) averaged over all games played

player_eff <- function(data, player_name = NULL) {

  # Stop early if someone passes the wrong type of objec
  if (!is.data.frame(data)) stop("Data must be a data frame")

  # Make sure the dataset has all the columns we need to do the calculation
  # This check helps the user fix their data quickly instead of getting an error deep in the code
  required_cols <- c("Player", "PTS", "TRB", "AST", "TOV")
  if (!all(required_cols %in% colnames(data))) stop("Missing required columns")

  # If a specific player is requested, filter the data now so the rest of the function stays simple
  if (!is.null(player_name)) {
    data <- data[data$Player == player_name, ]

    # Let the user know if the name wasn't found – better than returning nothing silently
    if (nrow(data) == 0) {
      message("Player not found")
      return(NA)
    }
  }

  # Add up stats and subtract turnovers for every row
  # Then group by player and take the mean
  # na.rm = TRUE makes sure a few missing values don't ruin the whole average
  avg_eff <- tapply(data$PTS + data$TRB + data$AST - data$TOV,
                    data$Player,
                    mean,
                    na.rm = TRUE)

  # When the user asked for one player, return just a number
  if (!is.null(player_name)) {
    return(avg_eff[player_name])
  }

  # When no player is specified, return the full list so the user can see everyone's average
  return(avg_eff)
}
