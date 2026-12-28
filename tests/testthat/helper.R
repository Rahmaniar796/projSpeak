K <- paste0("K", 1:5); P <- paste0("P", 1:4)
quick <- function(...) { s <- ps_sim(...); s$fit <- projspeak(s$ind, s$prod, K, P, se = FALSE); s }
