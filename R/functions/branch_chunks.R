# R/functions/branch_chunks.R - coarse-grained model-fitting shards
#
# Keep the high-cardinality multiverse grid as data, not as target graph
# structure. targets sees O(number of chunks), while each worker executes a
# sequential chunk of branch fits and writes one parquet file.

model_chunk_size <- function(config) {
  size <- config$model_chunk_size %||% 50L
  size <- as.integer(size)
  if (is.na(size) || size < 1L) {
    stop("model_chunk_size must be a positive integer")
  }
  size
}

model_runtime_priority <- function(model) {
  dplyr::case_when(
    grepl("rmanova", model) ~ 1L,
    grepl("intercept", model) ~ 2L,
    grepl("cong_slope", model) ~ 3L,
    grepl("full_slope", model) ~ 4L,
    TRUE ~ 5L
  )
}

split_branch_specs <- function(branch_specs, config) {
  if (!is.data.frame(branch_specs) || nrow(branch_specs) == 0L) {
    stop("branch_specs must be a non-empty data frame")
  }

  size <- model_chunk_size(config)
  out <- branch_specs %>%
    dplyr::mutate(runtime_priority = model_runtime_priority(.data$model)) %>%
    dplyr::arrange(.data$runtime_priority, .data$idx) %>%
    dplyr::mutate(chunk_id = as.integer((dplyr::row_number() - 1L) %/% size + 1L)) %>%
    split(.$chunk_id)

  log_pipeline(
    logger::INFO,
    "Split {nrow(branch_specs)} model branches into {length(out)} chunk(s) of up to {size} branch(es)"
  )

  unname(out)
}
