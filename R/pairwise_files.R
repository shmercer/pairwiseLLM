#' Write JudgmentLLM pairwise input JSONL
#'
#' @param responses Data frame with character `item_id` and `text` columns.
#'   Empty text is preserved. Enable it explicitly in the input configuration
#'   if needed.
#' @param pairs Data frame with character `pair_id`, `pair_uid`,
#'   `left_item_id`, `right_item_id` and `trait_id` columns and a
#'   `presented_order` list-column of two-ID character vectors. Optional
#'   columns are `original_order` (the left and right IDs in that order),
#'   `source_pair_uid`, `repetition_index`, `is_reversal` and
#'   `reversal_group`. Use character `NA` only for absent optional IDs.
#' @param path Destination JSONL file in an existing directory.
#' @return The written path, invisibly.
#' @details These writers serialize UTF-8 schema-one records in the supplied
#'   order. They preserve character identifiers, including leading zeros.
#'   Supply a unique occurrence ID per row, including intentional repeats and
#'   reversals. Supply presentations that have already been scheduled.
#'   Files are published only after all rows pass local checks. An existing
#'   destination is an error. Use [validate_pairwise()] to verify cross-file
#'   references. Existing backend-format sources can be used by path.
#' @seealso [pairwise_spec()]
#' @family installed backend
#' @export
write_pairwise_responses <- function(responses, path) {
  pairwise_table(responses, "responses", c("item_id", "text"), unique_id = "item_id")
  pairwise_write_jsonl(responses, path, function(row) {
    list(schema_version = 1L, item_id = pairwise_value(row$item_id, "id", "responses.item_id"),
         text = pairwise_value(row$text, "text", "responses.text"))
  })
}

#' @rdname write_pairwise_responses
#' @export
write_pairwise_pairs <- function(pairs, path) {
  check_pairwise_pairs_table(pairs)
  pairwise_write_jsonl(pairs, path, pairwise_pair_wire)
}

check_pairwise_pairs_table <- function(pairs) {
  ids <- c("pair_id", "pair_uid", "left_item_id", "right_item_id", "trait_id")
  optional <- c("original_order", "source_pair_uid", "repetition_index", "is_reversal", "reversal_group")
  pairwise_table(pairs, "pairs", c(ids, "presented_order"), optional, unique_id = "pair_uid")
}

pairwise_pair_wire <- function(row) {
  ids <- c("pair_id", "pair_uid", "left_item_id", "right_item_id", "trait_id")
  values <- pairwise_fields(row[ids], stats::setNames(rep(list("id"), length(ids)), ids), "pairs")
  original <- c(values$left_item_id, values$right_item_id)
  presented <- row$presented_order
  if (anyDuplicated(original) || !is.character(presented) || length(presented) != 2L ||
      !setequal(presented, original) ||
      ("original_order" %in% names(row) &&
        !identical(enc2utf8_checked(row$original_order), original))) {
    pairwise_config_error("pairs.order", "original and presented orders must agree with both item IDs")
  }
  out <- c(list(schema_version = 1L), values,
           list(original_order = as.list(original), presented_order = as.list(enc2utf8(unname(presented)))))
  for (key in intersect(c("source_pair_uid", "reversal_group"), names(row))) {
    if (!identical(row[[key]], NA_character_)) {
      out[[key]] <- pairwise_value(row[[key]], "id", paste("pairs", key, sep = "."))
    }
  }
  c(out, pairwise_fields(row[intersect(c("repetition_index", "is_reversal"), names(row))],
                         list(repetition_index = "nonnegative_integer", is_reversal = "logical"), "pairs"))
}

enc2utf8_checked <- function(x) {
  if (is.character(x) && !is.object(x) && is.null(dim(x))) enc2utf8(unname(x))
}

pairwise_table <- function(x, field, required, optional = character(), unique_id) {
  if (!is.data.frame(x)) pairwise_config_error(field, "supply a data frame")
  pairwise_object(as.list(x), field, required, optional)
  ids <- x[[unique_id]]
  if (!is.character(ids) || is.object(ids) || !is.null(dim(ids)) || anyDuplicated(ids)) {
    pairwise_config_error(field, sprintf("supply distinct character %s values", unique_id))
  }
}

pairwise_criteria_wire <- function(criteria) {
  required <- c("trait_id", "name", "description")
  pairwise_table(criteria, "criteria", required, unique_id = "trait_id")
  if (!nrow(criteria)) pairwise_config_error("criteria", "supply at least one criterion")
  lapply(seq_len(nrow(criteria)), function(i) {
    pairwise_fields(lapply(as.list(criteria[required]), `[[`, i),
                    list(trait_id = "id", name = "nonblank", description = "text"), "criteria")
  })
}

pairwise_write_jsonl <- function(table, path, row_wire) {
  columns <- as.list(table)
  pairwise_write_file(path, function(con) {
    for (row in seq_len(nrow(table))) {
      record <- row_wire(lapply(columns, `[[`, row))
      writeBin(charToRaw(pairwise_jsonl_line(record)), con)
    }
  })
}

pairwise_jsonl_line <- function(record) paste0(pairwise_encode_json(record), "\n")

pairwise_base_dir <- function(path) {
  path <- pairwise_path(path, "base_dir", getwd())
  result <- tryCatch(normalizePath(pairwise_os_path(path), winslash = "/", mustWork = TRUE),
                     warning = function(w) NULL, error = function(e) NULL)
  if (is.null(result) || !dir.exists(result)) {
    pairwise_config_error("base_dir", "use an existing local directory")
  }
  pairwise_path_utf8(result)
}

pairwise_path <- function(path, field, base_dir = getwd()) {
  path <- pairwise_path_utf8(path)
  path <- pairwise_value(path, "nonblank", field)
  if (grepl("^[A-Za-z][A-Za-z0-9+.-]*://|[\\x00-\\x1f\\x7f]", path, perl = TRUE, useBytes = TRUE)) {
    pairwise_config_error(field, "use a local file path")
  }
  if (startsWith(path, "~")) path <- pairwise_path_utf8(path.expand(pairwise_os_path(path)))
  if (.Platform$OS.type == "windows") {
    path <- chartr("\\", "/", path)
    if (grepl("^[A-Za-z]:/|^//[^/]+/[^/]+", path, useBytes = TRUE)) return(path)
    if (grepl("^([A-Za-z]:|/)", path, useBytes = TRUE)) {
      pairwise_config_error(field, "use an absolute or unambiguous relative path")
    }
  } else if (startsWith(path, "/")) {
    return(path)
  }
  base_dir <- pairwise_path_utf8(base_dir)
  paste0(base_dir, if (!endsWith(base_dir, "/")) "/", path)
}

pairwise_path_utf8 <- function(path) {
  # On POSIX an ASCII locale can return an unmarked UTF-8 path from getwd()
  # or normalizePath(). Keep the filesystem bytes intact.
  if (.Platform$OS.type == "unix" && is.character(path) && length(path) == 1L &&
      !is.na(path) && Encoding(path) == "unknown" && !l10n_info()[["UTF-8"]] &&
      validUTF8(path) && is.na(iconv(path, to = "UTF-8"))) Encoding(path) <- "UTF-8"
  path
}

pairwise_os_path <- function(path) {
  # The backend and the JSON sources use UTF-8 filesystem bytes on POSIX.
  # Base R file operations under LC_CTYPE=C require unmarked paths.
  if (.Platform$OS.type == "unix") Encoding(path) <- "unknown"
  path
}

pairwise_write_file <- function(path, write) {
  path <- pairwise_path(path, "path")
  target <- pairwise_os_path(path)
  fail <- function() {
    stop(errorCondition(
      "Could not publish the pairwise file. Use a new destination in a writable local directory.",
      class = "pairwisellm_file_write_failed"
    ))
  }
  staged <- tempfile(".pairwise-", tmpdir = dirname(target))
  if (!dir.create(staged, mode = "0700", showWarnings = FALSE)) fail()
  on.exit(unlink(staged, recursive = TRUE), add = TRUE)
  temp <- file.path(staged, "content")
  tryCatch({
    con <- file(temp, "wb")
    tryCatch(write(con), finally = close(con))
    if (!isTRUE(Sys.chmod(temp, mode = "0600", use_umask = FALSE))) fail()
    # The same-directory hard link publishes the complete file exclusively,
    # even if a different writer claimed the destination while we staged it.
    if (!isTRUE(suppressWarnings(file.link(temp, target)))) fail()
  }, warning = function(w) fail(), error = function(e) {
    if (inherits(e, c("pairwisellm_invalid_spec", "pairwisellm_unverified_batch_research"))) stop(e)
    fail()
  })
  invisible(path)
}

#' Author and copy JudgmentLLM pairwise templates
#'
#' @param text One UTF-8 template string. Use documented JudgmentLLM
#'   placeholders. For V3 these include `criterion`, `first_response`,
#'   `second_response`, `exemplars` and `output_instructions`. V4
#'   question templates receive criterion, exemplars and output instructions.
#' @param advanced Enable the backend's sandboxed advanced template syntax.
#' @param path File to read or new file to write.
#' @param template A template returned by `pairwise_template()` or
#'   `read_pairwise_template()`.
#' @param executable Installed console path for [pairwisellm_backend()].
#' @return An editable template object, the pairwise preset IDs reported by the
#'   installed console, or the written path invisibly.
#' @details Template authoring is explicit. Files use UTF-8 with LF line
#'   endings and preserve final-newline presence. The backend validates
#'   protected content and advanced syntax when you validate or preview the
#'   configuration. Copy the installed V3 forced-choice preset with
#'   `copy_pairwise_preset()`. The copy is editable and the installed preset
#'   is immutable. File destinations must be new. Publication requires a local
#'   filesystem that supports hard links.
#' @seealso [pairwise_prompt()], [preview_pairwise()]
#' @family installed backend
#' @export
pairwise_template <- function(text, advanced = FALSE) {
  text <- pairwise_value(text, "nonblank", "template.text")
  if (grepl("\r", text, fixed = TRUE) || startsWith(text, "\ufeff")) {
    pairwise_config_error("template.text", "use LF line endings and UTF-8 without a BOM")
  }
  advanced <- pairwise_value(advanced, "logical", "template.advanced")
  structure(list(text = text, advanced = advanced), class = "pairwise_template")
}

validate_pairwise_template <- function(template) {
  if (!identical(class(template), "pairwise_template")) {
    pairwise_config_error("prompt.template", "use pairwise_template()")
  }
  fields <- unclass(template)
  pairwise_object(fields, "template", required = c("text", "advanced"))
  pairwise_template(fields$text, fields$advanced)
}

#' @rdname pairwise_template
#' @export
read_pairwise_template <- function(path, advanced = FALSE) {
  read_pairwise_template_file(path, advanced, 262144L)
}

read_pairwise_template_file <- function(path, advanced, max_bytes) {
  path <- pairwise_os_path(pairwise_path(path, "template.path"))
  bytes <- tryCatch({
    if (isTRUE(utils::file_test("-f", path))) readBin(path, "raw", n = min(max_bytes + 1, .Machine$integer.max))
  }, warning = function(w) NULL, error = function(e) NULL)
  if (is.null(bytes) || length(bytes) > max_bytes || any(bytes == as.raw(0L))) {
    pairwise_config_error("template.path", "use a readable regular UTF-8 file within the source limit")
  }
  text <- rawToChar(bytes)
  Encoding(text) <- "UTF-8"
  pairwise_template(text, advanced)
}

#' @rdname pairwise_template
#' @export
write_pairwise_template <- function(template, path) {
  template <- validate_pairwise_template(template)
  pairwise_write_file(path, function(con) writeBin(charToRaw(template$text), con))
}

#' @rdname pairwise_template
#' @export
list_pairwise_presets <- function(executable = NULL) {
  backend <- pairwisellm_backend(executable)
  process <- run_backend_process(backend$executable, c("templates", "list"), max_output_bytes = 4096L)
  if (!identical(process$status, 0L)) pairwise_backend_command_error("templates list", process$status)
  lines <- strsplit(process$stdout, "\r?\n")[[1L]]
  preset <- "pairwise_forced_choice"
  known <- startsWith(lines, paste0(preset, "\t"))
  if (sum(known) != 1L) pairwise_backend_protocol_error("templates list", process$status)
  preset
}

#' @rdname pairwise_template
#' @export
copy_pairwise_preset <- function(path, executable = NULL) {
  backend <- pairwisellm_backend(executable)
  directory <- pairwise_tempdir()
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  source <- file.path(directory, "preset.txt")
  process <- run_backend_process(backend$executable,
    c("templates", "init", "--preset=pairwise_forced_choice", paste0("--output=", source)),
    max_output_bytes = 4096L)
  if (!identical(process$status, 0L)) pairwise_backend_command_error("templates init", process$status)
  write_pairwise_template(read_pairwise_template(source), path)
}

pairwise_tempdir <- function() {
  directory <- tempfile("pairwisellm-preflight-")
  if (!dir.create(directory, mode = "0700", showWarnings = FALSE)) {
    stop(errorCondition("Could not create a private pairwise staging directory.",
                        class = "pairwisellm_file_write_failed"))
  }
  directory
}
