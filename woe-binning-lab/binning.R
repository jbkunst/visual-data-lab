quantile_cuts <- function(x, n) {
  x <- x[is.finite(x)]
  breaks <- as.numeric(quantile(x, seq_len(n - 1L) / n, type = 1))
  unique(breaks[breaks > min(x)])
}

parse_cuts <- function(text, x) {
  text <- trimws(text)
  if (!nzchar(text)) return(numeric())
  cuts <- suppressWarnings(as.numeric(strsplit(text, ",", fixed = TRUE)[[1]]))
  if (endsWith(text, ",") || any(!is.finite(cuts)) || is.unsorted(cuts, strictly = TRUE)) {
    stop("Enter increasing numbers separated by commas.")
  }
  counts <- tabulate(findInterval(x[is.finite(x)], cuts) + 1L, length(cuts) + 1L)
  if (any(counts == 0L)) stop("Each interval must contain training observations.")
  cuts
}

bin_profile <- function(x, bad, training, cuts) {
  boundaries <- c(-Inf, cuts, Inf)
  labels <- sprintf("[%s, %s)", head(boundaries, -1L), tail(boundaries, -1L))
  bin <- findInterval(x, cuts) + 1L
  if (anyNA(x)) {
    labels <- c(labels, "Missing")
    bin[is.na(x)] <- length(labels)
  }
  goods <- tabulate(bin[training & !bad], length(labels))
  bads <- tabulate(bin[training & bad], length(labels))
  count <- goods + bads
  # Apply the half-count correction to observed training bins only.
  observed <- count > 0L
  good_share <- (goods[observed] + 0.5) / (sum(goods) + 0.5 * sum(observed))
  bad_share <- (bads[observed] + 0.5) / (sum(bads) + 0.5 * sum(observed))
  woe <- iv <- numeric(length(labels))
  woe[observed] <- log(bad_share / good_share)
  iv[observed] <- (bad_share - good_share) * woe[observed]
  list(cuts = cuts, encoded = woe[bin],
    values = data.frame(bin = labels[observed], good = goods[observed], bad = bads[observed],
      default_rate = bads[observed] / count[observed], population_share = count[observed] / sum(count),
      woe = woe[observed], bin_iv = iv[observed]), total_iv = sum(iv))
}

score_metrics <- function(profiles, bad, training) {
  design <- matrix(1, nrow = length(bad), ncol = 1L)
  if (length(profiles)) design <- cbind(design, vapply(profiles, `[[`, numeric(length(bad)), "encoded"))
  fit <- glm.fit(design[training, , drop = FALSE], as.integer(bad[training]), family = binomial())
  beta <- fit$coefficients
  beta[is.na(beta)] <- 0  # Collinear columns contribute nothing beyond the retained columns.
  score <- drop(design[!training, , drop = FALSE] %*% beta)
  y <- bad[!training]
  n_bad <- sum(y)
  auc <- (sum(rank(score)[y]) - n_bad * (n_bad + 1) / 2) / (n_bad * sum(!y))
  ordered <- order(score, decreasing = TRUE)
  end <- !duplicated(score[ordered], fromLast = TRUE)
  gap <- cumsum(y[ordered]) / n_bad - cumsum(!y[ordered]) / sum(!y)
  c(auc = auc, gini = 2 * auc - 1, ks = max(abs(gap[end])))
}
