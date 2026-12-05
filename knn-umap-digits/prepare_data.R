# From the repository root: Rscript knn-umap-digits/prepare_data.R [mnist|fashion]
# Each source is an existing 10,000-image sample of its training corpus. The
# held-out split is for this experiment, not the official benchmark test set.
library(uwot)
source("knn-umap-digits/neighbors.R")
set.seed(20261205)
folder <- "knn-umap-digits"
args <- commandArgs(trailingOnly = TRUE)
dataset <- if (length(args)) args[[1]] else "mnist"
stopifnot(dataset %in% c("mnist", "fashion"))
dir.create(file.path(folder, "data"), showWarnings = FALSE)
digits <- readRDS(file.path("dimensionality-reduction", "data",
  if (dataset == "fashion") "fashion-mnist.rds" else "mnist.rds"))
classes <- if (dataset == "fashion") levels(digits$label) else as.character(0:9)
# Both experiments use stable class codes 0–9 for votes and colors; display
# names are kept separately so classification never depends on UI wording.
labels <- as.character(match(as.character(digits$label), classes) - 1L)
test_id <- sort(unlist(lapply(as.character(0:9), function(label) {
  sample(which(labels == label), 200L)
})))
train_id <- setdiff(seq_len(nrow(digits$x)), test_id)
# The repository sample was rounded to three decimals. Restore its original
# 8-bit levels so loaded examples and the canvas have identical pixel values.
pixels <- round(digits$x * 255) / 255
train <- unname(pixels[train_id, , drop = FALSE])
test <- unname(pixels[test_id, , drop = FALSE])

message("Fit UMAP on 8,000 training images only")
model <- umap(
  train, n_neighbors = 15, min_dist = 0.1, metric = "euclidean",
  n_components = 2, n_epochs = 300, ret_model = TRUE,
  n_threads = 1, n_sgd_threads = 1, verbose = FALSE
)
xy <- unname(model$embedding)
# Save a real portable uwot model, including its neighbor index.
model_archive <- tempfile(fileext = ".uwot")
model <- save_uwot(model, model_archive)

message("Transform held-out images and calculate exact neighbors")
set.seed(20261205)
test_xy <- unname(umap_transform(test, model, n_threads = 1, n_sgd_threads = 1, verbose = FALSE))
max_k <- 30L
test_nn <- matrix(NA_integer_, nrow(test), max_k)
norm <- rowSums(train^2)
# Matrix multiplication in batches avoids a full test-by-train distance matrix.
for (start in seq(1L, nrow(test), by = 100L)) {
  rows <- start:min(start + 99L, nrow(test))
  distance <- outer(rowSums(test[rows, , drop = FALSE]^2), norm, "+") -
    2 * tcrossprod(test[rows, , drop = FALSE], train)
  test_nn[rows, ] <- t(apply(distance, 1, function(d) head(order(d, seq_along(d)), max_k)))
}
test_nn2 <- FNN::get.knnx(xy, test_xy, k = max_k)$nn.index

# The fixed grid stores neighbor IDs once; changing k only changes the vote.
xlim <- range(xy[, 1]); ylim <- range(xy[, 2])
xlim <- xlim + c(-1, 1) * diff(xlim) * 0.04
ylim <- ylim + c(-1, 1) * diff(ylim) * 0.04
grid_size <- 100L
grid_x <- seq(xlim[1], xlim[2], length.out = grid_size + 1L)
grid_y <- seq(ylim[1], ylim[2], length.out = grid_size + 1L)
grid <- expand.grid(
  x = head(grid_x, -1) + diff(grid_x)[1] / 2,
  y = head(grid_y, -1) + diff(grid_y)[1] / 2
)
grid_nn <- FNN::get.knnx(xy, as.matrix(grid), k = max_k)$nn.index
saveRDS(list(
  train = train, label = labels[train_id], xy = xy, squared_norm = norm,
  test = test, test_label = labels[test_id], test_xy = test_xy,
  test_nn = test_nn, test_nn2 = test_nn2, train_id = train_id, test_id = test_id,
  grid_nn = grid_nn, grid_size = grid_size, xlim = xlim, ylim = ylim,
  max_k = max_k, source = digits$source, seed = 20261205L,
  class_names = setNames(classes, as.character(0:9)),
  uwot_version = as.character(packageVersion("uwot"))
), file.path(folder, "data", if (dataset == "fashion") "fashion.rds" else "digits.rds"), compress = "xz")
stopifnot(file.copy(model_archive, file.path(folder, "data",
  if (dataset == "fashion") "fashion.uwot" else "umap.uwot"), overwrite = TRUE))
unload_uwot(model)
message("Saved model, split, projections, and neighbor IDs")
