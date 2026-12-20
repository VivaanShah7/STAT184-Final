
defense <- read.csv(file.choose())   
standings <- read.csv(file.choose())

standings$team <- sub("^.* ", "", standings$team)


print(setdiff(defense$team, standings$team))
print(setdiff(standings$team, defense$team))

teams <- merge(defense, standings, by = "team")
print(nrow(teams)) 

teams$third_down_pct <- 100 * teams$conversions / teams$attempts

teams$win_pct <- 100 * (teams$wins + 0.5 * teams$ties) /
  (teams$wins + teams$losses + teams$ties)


print(summary(teams[c("third_down_pct", "win_pct")]))

example_teams <- teams$team %in% c("Eagles", "Browns", "Rams")
print(teams[example_teams, c("team", "wins", "third_down_pct", "win_pct")])

fit <- lm(win_pct ~ third_down_pct, data = teams)
print(summary(fit))

rmse <- sqrt(mean(residuals(fit)^2))
eagles <- subset(teams, team == "Eagles")

print(c(RMSE = rmse,
        Eagles_fitted_win_pct = predict(fit, newdata = eagles)))
plot(
  teams$third_down_pct,
  teams$win_pct,
  xlab = "Opponent third-down conversion rate (%)",
  ylab = "Winning percentage (%)",
  main = "Third-down defense and winning in the 2025 NFL season",
  pch = 19,
  col = "darkgreen"
)

abline(fit, col = "blue", lwd = 2)