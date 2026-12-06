p2_schedule <- function(trait_id = "overall_writing_quality", n = 4L) {
  pairs <- data.frame(
    pair_id = "01", pair_uid = sprintf("%03d", 1:4),
    left_item_id = "001", right_item_id = "002", trait_id = trait_id,
    source_pair_uid = c(NA_character_, rep("001", 3L)),
    repetition_index = c(0L, 0L, 1L, 2L), is_reversal = c(FALSE, TRUE, FALSE, FALSE)
  )
  pairs$presented_order <- list(c("001", "002"), c("002", "001"),
                                c("001", "002"), c("001", "002"))
  pairs[seq_len(n), ]
}

p2_manifest_sha <- function(path) {
  con <- file(pairwiseLLM:::pairwise_os_path(path), "rb")
  on.exit(close(con))
  paste0(openssl::sha256(con))
}

p2_frozen_binary <- function() {
  tibble::tibble(object1 = c("001", "002", "001"),
                 object2 = c("002", "001", "002"), result = c(1, 0, 0))
}
