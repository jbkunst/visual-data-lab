# From the repository root: Rscript knn-umap-digits/validate.R
# Checks exact distances, ties, split isolation, image orientation, and reactive
# prediction snapshots. Uses committed data and no external services.
options(sass.cache = FALSE)
setwd("knn-umap-digits")
source("app.R")

for (dataset in names(datasets)) {
  digits <- datasets[[dataset]]
  umap_model <- models[[dataset]]
  stopifnot(
    identical(dim(digits$train), c(8000L, 784L)),
    identical(dim(digits$test), c(2000L, 784L)),
    length(intersect(digits$train_id, digits$test_id)) == 0L,
    all(is.finite(digits$xy)), all(is.finite(digits$test_xy)),
    nrow(umap_model$embedding) == 8000L,
    isTRUE(all.equal(unname(umap_model$embedding), digits$xy))
  )
  for (i in c(1L, 80L, 777L)) {
    brute <- sqrt(rowSums(sweep(digits$train, 2, digits$test[i, ], "-")^2))
    exact <- pixel_neighbors(digits$train, digits$test[i, ], digits$max_k, digits$squared_norm)
    stopifnot(identical(exact$id, head(order(brute), digits$max_k)),
      identical(exact$id, as.integer(digits$test_nn[i, ])),
      isTRUE(all.equal(exact$distance, brute[exact$id])))
  }
  stopifnot(length(digits$class_names) == 10L, all(names(digits$class_names) == as.character(0:9)))
}
digits <- datasets$mnist
stopifnot(neighbor_vote(1:4, c("7", "1", "1", "7"))$label == "7")
# An asymmetric synthetic image catches rotations, transposition, and flips.
image <- rep(0, 784); image[2] <- 1; image[30] <- 0.5
decoded <- png::readPNG(base64enc::base64decode(sub("^data:image/png;base64,", "", digit_uri(image))))
stopifnot(decoded[1, 2] == 1, abs(decoded[2, 2] - 0.5) < 1/255, decoded[2, 1] == 0)
fixed_xy <- digits$xy

shiny::testServer(server, {
  session$setInputs(dataset = "mnist", k = 10, regions = TRUE, neighbor_space = "pixels")
  session$setInputs(example = 1)
  result <- comparison()
  stopifnot(length(result$a) == 10L, length(result$b) == 10L,
    length(result$shared) + length(result$lost) == 10L,
    length(result$shared) + length(result$new) == 10L,
    sum(result$vote$votes) == 10L)
  snapshot <- query()
  # Force every rendered output, including serialization of chart options.
  for (name in c("map", "votes", "comparison", "neighbor_list", "inspected_image", "query_caption")) {
    stopifnot(!is.null(output[[name]]))
  }
  for (k in c(1L, 3L, 30L)) {
    session$setInputs(k = k)
    stopifnot(identical(query(), snapshot), length(comparison()$a) == k,
      length(comparison()$b) == k, sum(comparison()$vote$votes) == k)
    stopifnot(startsWith(region_image(), "data:image/png;base64,"))
  }
  session$setInputs(neighbor_space = "map", inspect = 55)
  stopifnot(inspected() == 55L, !is.null(output$neighbor_list))
  session$setInputs(regions = FALSE)
  stopifnot(is.null(region_image()))
  session$setInputs(map_digit = 55)
  stopifnot(query()$training_id == 55L, identical(query()$pixels, digits$train[55, ]),
    !(55L %in% query()$nn$id), !(55L %in% query()$nn2$id))
  session$setInputs(map_position = unname(digits$xy[63, ]))
  stopifnot(query()$training_id == 63L, identical(query()$pixels, digits$train[63, ]),
    !(63L %in% query()$nn$id), !(63L %in% query()$nn2$id))
  # A submitted canvas image is transformed exactly once per prediction.
  session$setInputs(drawing = unname(digits$test[1, ]))
  first_xy <- query()$xy
  stopifnot(is.null(query()$truth), identical(query()$pixels, unname(digits$test[1, ])))
  session$setInputs(k = 5)
  stopifnot(identical(query()$xy, first_xy))
  session$setInputs(drawing = unname(digits$test[1, ]))
  stopifnot(identical(query()$xy, first_xy))
  session$setInputs(drawing = rep(0, 784))
  stopifnot(identical(query()$xy, first_xy))
  session$setInputs(clear = 1)
  stopifnot(is.null(query()), is.null(inspected()))
  session$setInputs(dataset = "fashion", k = 10, regions = TRUE)
  stopifnot(is.null(query()), is.null(inspected()), identical(active(), datasets$fashion),
    class_names()["0"] == "T-shirt/top")
  session$setInputs(example = 2)
  stopifnot(length(comparison()$a) == 10L, sum(comparison()$vote$votes) == 10L,
    identical(query()$pixels, datasets$fashion$test[query()$test_id, ]))
  for (name in c("map", "votes", "comparison", "neighbor_list", "test_reference")) {
    stopifnot(!is.null(output[[name]]))
  }
  session$setInputs(map_position = unname(datasets$fashion$xy[63, ]))
  stopifnot(query()$training_id == 63L, !(63L %in% comparison()$a), !(63L %in% comparison()$b))
  session$setInputs(drawing = unname(datasets$fashion$test[1, ]))
  fashion_xy <- query()$xy
  stopifnot(all(is.finite(fashion_xy)), is.null(query()$truth))
  session$setInputs(k = 30)
  stopifnot(identical(query()$xy, fashion_xy), length(comparison()$a) == 30L)
  session$setInputs(dataset = "mnist")
  stopifnot(is.null(query()), is.null(inspected()), identical(active(), datasets$mnist))
})
stopifnot(identical(digits$xy, fixed_xy))
words <- strsplit(trimws(paste(readLines("readme.md"), collapse = " ")), "\\s+")[[1]]
stopifnot(length(words) <= 80)
invisible(lapply(models, uwot::unload_uwot))
cat("Passed: distances, split, orientation, ties, outputs, controls, and fixed projection.\n")
