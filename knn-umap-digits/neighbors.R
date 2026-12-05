# Exact Euclidean distances in the original pixel space. Scaling every pixel
# by 1/255 changes units only; there is no centering, cropping, PCA, or resizing.
pixel_neighbors <- function(train, query, k, squared_norm = rowSums(train^2), exclude = integer()) {
  distance <- pmax(0, squared_norm + sum(query^2) - 2 * drop(train %*% query))
  distance[exclude] <- Inf
  ids <- head(order(distance, seq_along(distance)), k)
  list(id = ids, distance = sqrt(distance[ids]))
}

# Break multiclass vote ties by the closest neighbor belonging to a tied class.
# The same deterministic rule is used for the query, test set, and region grid.
neighbor_vote <- function(ids, labels) {
  votes <- tabulate(as.integer(labels[ids]) + 1L, nbins = 10L)
  tied <- as.character(which(votes == max(votes)) - 1L)
  prediction <- labels[ids][which(labels[ids] %in% tied)[1L]]
  list(label = prediction, votes = votes, share = max(votes) / length(ids))
}

predict_neighbors <- function(ids, labels, k) {
  vapply(seq_len(nrow(ids)), function(i) {
    neighbor_vote(ids[i, seq_len(k)], labels)$label
  }, character(1))
}

# IDX/MNIST vectors are row-major, with the top row first. PNGs use that same
# orientation; the browser canvas sends exactly this order as well.
digit_uri <- function(pixels) {
  bytes <- png::writePNG(matrix(pixels, 28, 28, byrow = TRUE))
  paste0("data:image/png;base64,", base64enc::base64encode(bytes))
}
