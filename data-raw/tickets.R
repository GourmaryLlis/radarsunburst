# Deterministic fictional tickets. Each ticket has one primary issue.
# Counts determine angles. Two yes/no flags on each row determine the rates.
mix <- data.frame(
  category = rep(c("Delivery", "Billing", "Returns", "Account", "Other"), c(3, 3, 2, 2, 1)),
  issue = c("Delay", "Delay", "Missing", "Payment", "Payment", "Invoice",
            "Refund", "Exchange", "Login", "Profile", NA),
  detail = c("Local", "Overseas", NA, "Card", "Wallet", rep(NA, 6)),
  tickets = c(120, 80, 120, 100, 70, 70, 130, 90, 80, 60, 80)
)
leaf <- rep(seq_len(nrow(mix)), mix$tickets)
radar_tickets <- mix[leaf, 1:3]
rownames(radar_tickets) <- NULL
radar_tickets$id <- sprintf("T%04d", seq_len(nrow(radar_tickets)))
# Assign outcomes at the most detailed level. Parent rates then follow
# from the ticket counts, even when children have very different outcomes.
index <- sequence(mix$tickets)
flag <- function(step, counts) {
  stopifnot(length(counts) == nrow(mix), all(counts >= 0 & counts <= mix$tickets))
  # Both steps are coprime to every leaf size. Spread successes over IDs.
  100 * ((index * step) %% mix$tickets[leaf] < counts[leaf])
}
radar_tickets$reply <- flag(37, c(110, 64, 98, 76, 43, 49, 114, 84, 48, 29, 60))
radar_tickets$solved <- flag(43, c(60, 8, 76, 95, 21, 32, 54, 78, 72, 26, 66))
stopifnot(nrow(radar_tickets) == 1000, !anyDuplicated(radar_tickets$id))
write.csv(radar_tickets, "data-raw/tickets.csv", row.names = FALSE)
save(radar_tickets, file = "data/radar_tickets.rda", version = 3)
