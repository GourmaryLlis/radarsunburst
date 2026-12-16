# Deterministic fictional tickets. Each ticket has one primary issue.
# Counts determine angles. Two yes/no flags on each row determine the rates.
mix <- data.frame(
  category = rep(c("Delivery", "Billing", "Returns", "Account", "Other"), c(3, 3, 2, 2, 1)),
  issue = c("Delay", "Delay", "Missing", "Payment", "Payment", "Invoice",
            "Refund", "Exchange", "Login", "Profile", NA),
  detail = c("Local", "Overseas", NA, "Card", "Wallet", rep(NA, 6)),
  tickets = c(120, 80, 120, 100, 50, 90, 125, 75, 90, 70, 80)
)
radar_tickets <- mix[rep(seq_len(nrow(mix)), mix$tickets), 1:3]
rownames(radar_tickets) <- NULL
radar_tickets$id <- sprintf("T%04d", seq_len(nrow(radar_tickets)))
group <- match(radar_tickets$category, unique(mix$category))
n <- tabulate(group)[group]
index <- ave(seq_along(group), group, FUN = seq_along)
# Both multipliers are coprime with every category size. Each value 0..n-1
# occurs once per category, so the two marginals have exact counts.
flag <- function(step, rates) 100 * ((index * step) %% n < n * rates[group] / 100)
radar_tickets$reply <- flag(37, c(85, 70, 90, 55, 75))
radar_tickets$solved <- flag(43, c(45, 85, 60, 90, 55))
stopifnot(nrow(radar_tickets) == 1000, !anyDuplicated(radar_tickets$id))
write.csv(radar_tickets, "data-raw/tickets.csv", row.names = FALSE)
save(radar_tickets, file = "data/radar_tickets.rda", version = 3)
