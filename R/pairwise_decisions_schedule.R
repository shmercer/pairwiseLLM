#' Define a fixed comparative Decisions design
#'
#' @param pairs A data frame with character `ID1` and `ID2` columns in
#'   original order, such as a selection from [make_pairs()].
#' @param repetitions Positive whole number of repetitions per fixed pair.
#' @param include_reversals Add a reversed presentation after each base.
#' @return A Decisions design to pass as `pair_presentations` to
#'   [pairwise_spec()]. The specification supplies criterion order.
#' @seealso [pairwise_spec()], [prepare_pairwise_decisions_run()]
#' @family saved comparative runs
#' @export
make_pairwise_decisions_design <- function(pairs, repetitions = 1L, include_reversals = FALSE) {
  if (!is.data.frame(pairs) || !nrow(pairs)) {
    pairwise_config_error("pairs", "supply a nonempty data frame of fixed pairs")
  }
  pairwise_object(as.list(pairs), "pairs", c("ID1", "ID2"), c("text1", "text2"))
  structure(list(pairs = pairs[c("ID1", "ID2")],
    repetitions = pairwise_value(repetitions, "integer", "repetitions"),
    include_reversals = pairwise_value(include_reversals, "logical", "include_reversals")),
    class = "pairwise_decisions_design")
}

#' Save the scientific schedule for grouped comparative Decisions
#'
#' @param pairs For a fixed design, a data frame with character `ID1` and
#'   `ID2` columns in original order, such as a selection from [make_pairs()].
#'   Optional `text1` and `text2` columns are ignored. Responses are supplied
#'   separately to [pairwise_spec()].
#'   With `pair_presentations`, supply an expanded schedule in source,
#'   repetition, base then reversal, and member order. Use the columns of
#'   [write_pairwise_pairs()] and also supply character
#'   `source_presentation_id`, character `source_pair_uid`, zero-based
#'   `repetition_index` and logical `is_reversal` for every row. `pair_uid`
#'   is the original R occurrence ID. Optional `reversal_group` is the R ID.
#' @param pair_presentations Original JudgmentLLM pair presentation JSONL or CSV
#'   for an expanded schedule. Omit for a fixed design.
#' @param store Existing local directory that will hold the JudgmentLLM run.
#' @param path New destination for the R schedule file in an existing directory.
#' @param criteria For a fixed design, the same criterion data frame supplied to
#'   [pairwise_spec()], with character `trait_id`, `name` and `description`.
#' @param repetitions Positive whole number of repetitions per fixed pair.
#' @param include_reversals Add a reversed presentation after each fixed base
#'   presentation.
#' @return The schedule and bound presentation paths, invisibly, as
#'   `schedule_file` and `pair_presentations`.
#' @details A fixed design uses pair rows in supplied order, then repetitions,
#'   base before reversal, and criteria in their data-frame order within each
#'   presentation. Each row defines a separate source even if its item IDs
#'   repeat. The base presents `ID1` before `ID2`. Reversing swaps only the
#'   presented order. The function generates the source and occurrence IDs.
#'
#'   Save before dispatch and use the returned presentation path in
#'   [pairwise_spec()]. Its filename carries the schedule hash. For an expanded
#'   schedule it contains an exact copy of the original presentation file.
#'   JudgmentLLM seals both the source location and the source bytes. Keep the
#'   schedule file and record the exact run ID and executable manifest SHA-256
#'   for import.
#' @examples
#' folder <- tempfile("fixed-decisions-")
#' dir.create(folder)
#' criteria <- data.frame(trait_id = c("support", "clarity"),
#'   name = c("Support", "Clarity"),
#'   description = c("Compare the evidence.", "Compare the explanations."))
#' saved <- write_pairwise_decisions_schedule(
#'   data.frame(ID1 = "010", ID2 = "001"), store = folder,
#'   path = file.path(folder, "schedule.json"), criteria = criteria,
#'   repetitions = 2L, include_reversals = TRUE)
#' responses <- write_pairwise_responses(
#'   data.frame(item_id = c("010", "001"), text = c("First essay.", "Second essay.")),
#'   file.path(folder, "responses.jsonl"))
#' spec <- pairwise_spec("typesafe", "systemone", "jev-1.14.0", responses, criteria,
#'   pair_presentations = saved$pair_presentations, strict_capabilities = FALSE,
#'   execution = pairwise_execution(mode = "live", explanations = FALSE,
#'     request_grouping = list(mode = "auto", max_questions_per_request = 2L)))
#' config <- write_pairwise_spec(spec, file.path(folder, "config.json"))
#' # With the compatible installed backend, prepare locally as follows.
#' # prepare_pairwise_decisions_run(config, "study-01", folder, saved$schedule_file,
#' #   file.path(folder, "run.json"), provider = "typesafe")
#' @seealso [import_pairwise_decisions_results()]
#' @family installed backend
#' @export
write_pairwise_decisions_schedule <- function(pairs, pair_presentations = NULL, store, path,
                                              criteria = NULL, repetitions = 1L,
                                              include_reversals = FALSE) {
  if (is.null(pair_presentations)) {
    fixed <- pairwise_fixed_decisions(pairs, criteria, repetitions, include_reversals)
    schedule <- pairwise_grouped_decisions_schedule(fixed$pairs)
    source <- charToRaw(paste0(vapply(fixed$presentations, pairwise_jsonl_line, ""), collapse = ""))
    return(pairwise_write_bound_decisions(schedule, store, path, source, "jsonl"))
  }
  if (!missing(criteria) || !missing(repetitions) || !missing(include_reversals)) {
    pairwise_config_error("pair_presentations", "use fixed design controls with authored pairs")
  }
  schedule <- pairwise_grouped_decisions_schedule(pairs)
  store <- pairwise_base_dir(store)
  input <- pairwise_os_path(pairwise_path(pair_presentations, "pair_presentations"))
  format <- tolower(tools::file_ext(input))
  size <- file.size(input)
  if (!format %in% c("jsonl", "csv") || !pairwise_batch_count(size) ||
      size == 0 || size >= .Machine$integer.max) {
    pairwise_config_error("pair_presentations", "supply a readable JSONL or CSV presentation source")
  }
  source <- pairwise_batch_read_bytes(input, size, archive = FALSE)
  if (length(source) != size) {
    pairwise_config_error("pair_presentations", "could not read the complete presentation source")
  }
  pairwise_write_bound_decisions(schedule, store, path, source, format)
}

pairwise_write_bound_decisions <- function(schedule, store, path, source, format) {
  size <- length(source)
  if (size == 0 || size >= .Machine$integer.max) {
    pairwise_config_error("pair_presentations", "supply a nonempty presentation source below the file size limit")
  }
  digest <- paste0(openssl::sha256(source))
  bytes <- pairwise_decisions_schedule_bytes(schedule, store, digest, size, format)
  name <- pairwise_decisions_bound_filename(bytes, format)
  path <- pairwise_path(path, "path")
  bound <- file.path(dirname(path), name)
  if (identical(path, bound) || file.exists(pairwise_os_path(bound))) {
    pairwise_config_error("path", "use a directory without this bound presentation source")
  }
  # Publish the dispatchable source only after the schedule is on disk.
  suspendInterrupts({
    pairwise_write_file(path, function(con) writeBin(bytes, con))
    tryCatch(pairwise_write_file(bound, function(con) writeBin(source, con)),
      pairwisellm_file_write_failed = function(e) {
        unlink(pairwise_os_path(path))
        stop(e)
      })
  })
  invisible(list(schedule_file = path, pair_presentations = bound))
}

pairwise_fixed_decisions <- function(pairs, criteria, repetitions, include_reversals) {
  field <- "fixed pairs"
  if (!is.data.frame(pairs) || !nrow(pairs)) {
    pairwise_config_error(field, "supply a nonempty data frame")
  }
  pairwise_object(as.list(pairs), field, c("ID1", "ID2"), c("text1", "text2"))
  items <- lapply(pairs[c("ID1", "ID2")], function(ids) {
    if (is.null(enc2utf8_checked(ids))) pairwise_config_error(field, "supply character item IDs")
    vapply(ids, pairwise_value, "", rule = "id", field = field, USE.NAMES = FALSE)
  })
  if (any(items$ID1 == items$ID2)) pairwise_config_error(field, "each pair needs two distinct items")
  traits <- vapply(pairwise_criteria_wire(criteria), `[[`, "", "trait_id")
  repetitions <- pairwise_value(repetitions, "integer", "repetitions")
  include_reversals <- pairwise_value(include_reversals, "logical", "include_reversals")
  include_reversals <- as.logical(unclass(include_reversals))
  reversals <- if (include_reversals) c(FALSE, TRUE) else FALSE
  count <- as.double(nrow(pairs)) * length(traits) * repetitions * length(reversals)
  if (count >= .Machine$integer.max) pairwise_config_error(field, "supply fewer scheduled occurrences")

  sources <- seq_len(nrow(pairs))
  grid <- expand.grid(member = seq_along(traits), reversal = reversals,
                      repetition = seq_len(repetitions) - 1L, source = sources,
                      KEEP.OUT.ATTRS = FALSE)
  source_ids <- paste0("comparison-", sources)
  member_id <- function(source, member) paste("member", source, member, sep = "-")
  original <- Map(c, items$ID1, items$ID2)
  rows <- tibble::tibble(
    pair_uid = paste0("occurrence-", seq_len(nrow(grid))),
    pair_id = source_ids[grid$source], source_presentation_id = source_ids[grid$source],
    source_pair_uid = member_id(grid$source, grid$member),
    trait_id = traits[grid$member],
    left_item_id = items$ID1[grid$source], right_item_id = items$ID2[grid$source],
    original_order = original[grid$source],
    presented_order = Map(function(order, reversal) if (reversal) rev(order) else order,
                          original_order, grid$reversal),
    repetition_index = grid$repetition, is_reversal = grid$reversal,
    reversal_group = paste("reversal", grid$source, grid$repetition, sep = "-")
  )
  presentations <- lapply(sources, function(i) {
    list(source_presentation_id = source_ids[[i]], pair_id = source_ids[[i]],
         left_item_id = items$ID1[[i]], right_item_id = items$ID2[[i]],
         members = unname(Map(function(uid, trait) list(pair_uid = uid, trait_id = trait),
                              member_id(i, seq_along(traits)), traits)),
         schedule = list(repetitions = repetitions, include_reversals = include_reversals))
  })
  list(pairs = rows, presentations = presentations)
}

pairwise_grouped_decisions_schedule <- function(pairs) {
  required <- c("pair_id", "pair_uid", "left_item_id", "right_item_id", "trait_id", "presented_order",
                "source_presentation_id", "source_pair_uid", "repetition_index", "is_reversal")
  optional <- c("original_order", "reversal_group")
  pairwise_table(pairs, "pairs", required, optional, unique_id = "pair_uid")
  columns <- as.list(pairs[c(required, intersect(optional, names(pairs)))])
  wires <- lapply(seq_len(nrow(pairs)), function(i) {
    row <- lapply(columns, `[[`, i)
    presentation <- pairwise_value(row$source_presentation_id, "id", "pairs.source_presentation_id")
    pairwise_value(row$source_pair_uid, "id", "pairs.source_pair_uid")
    row$source_presentation_id <- NULL
    c(pairwise_pair_wire(row), list(source_presentation_id = presentation))
  })
  if (!length(wires) || anyDuplicated(pairs[c("source_presentation_id", "source_pair_uid",
                                            "repetition_index", "is_reversal")])) {
    pairwise_config_error("pairs", "supply each grouped Decisions occurrence exactly once")
  }
  list(wires = wires, keys = vapply(wires, `[[`, "", "pair_uid"))
}

pairwise_decisions_schedule_bytes <- function(schedule, store, digest, size, format) {
  charToRaw(pairwise_jsonl_line(list(
    kind = "pairwise_grouped_decisions_schedule", schema_version = 1L, store = store,
    source = list(sha256 = digest, byte_length = as.numeric(size), format = format),
    occurrences = schedule$wires
  )))
}

pairwise_decisions_bound_filename <- function(bytes, format) {
  paste0("pairwise-decisions-", openssl::sha256(bytes), ".", format)
}

pairwise_decisions_grouped_source <- function(manifest, source, schedule, store, schedule_file, fail) {
  format <- source[["format"]]
  size <- source[["byte_length"]]
  if (!identical(source[["schema_version"]], 1L) ||
      !identical(source[["presentation_source_commitment_version"]], 1L) ||
      !pairwise_string(format) || !format %in% c("jsonl", "csv") ||
      !pairwise_sha256(source[["raw_sha256"]]) || !pairwise_batch_count(size) || size == 0 ||
      !pairwise_string(source[["original_location"]]) ||
      !pairwise_batch_count(manifest[["presentation_count"]]) ||
      !pairwise_batch_count(manifest[["initial_transport_count"]])) fail()
  bytes <- pairwise_decisions_schedule_bytes(schedule, store, source$raw_sha256, size, format)
  expected <- pairwise_decisions_bound_filename(bytes, format)
  path <- pairwise_path(schedule_file, "schedule_file")
  saved <- schedule$saved_bytes %||% pairwise_decisions_read_bytes(path, length(bytes))
  if (!identical(basename(source$original_location), expected) || !identical(bytes, saved)) fail()
  list(requested_model = manifest$generation$model, role = "pair_presentations",
       raw_sha256 = source$raw_sha256, schedule_sha256 = paste0(openssl::sha256(bytes)),
       byte_length = size, format = format,
       presentation_count = manifest$presentation_count, initial_transport_count = manifest$initial_transport_count)
}

pairwise_bind_decisions_occurrences <- function(schedule, occurrences, source, schemas, run_id) {
  fail <- function() pairwise_decisions_error("ordered grouped occurrence crosswalk")
  if (length(occurrences) != length(schedule$wires)) fail()
  fields <- c("source_pair_uid", "pair_id", "trait_id", "left_item_id", "right_item_id",
              "original_order", "presented_order", "repetition_index", "is_reversal")
  for (i in seq_along(occurrences)) {
    occurrence <- occurrences[[i]]
    expected <- schedule$wires[[i]]
    if (!backend_json_object(occurrence) ||
        !identical(occurrence[["schema_version"]], 1L) ||
        !identical(occurrence[["occurrence_version"]], schemas$decisions_occurrence) ||
        !pairwise_decisions_identity(occurrence[["identity"]], run_id) ||
        !identical(occurrence[["source_presentation_id"]], expected$source_presentation_id) ||
        !pairwise_id(occurrence[["presentation_id"]]) ||
        !pairwise_id(occurrence[["task_id"]]) || !pairwise_id(occurrence[["question_key"]])) fail()
    pair <- occurrence[["pair"]]
    if (!backend_json_object(pair) || !identical(pair[["schema_version"]], 1L) ||
        !pairwise_id(pair[["pair_uid"]]) || !pairwise_id(pair[["reversal_group"]]) ||
        !pairwise_batch_same(pair, expected, fields)) fail()
  }
  # A repeated order still identifies a different original member and request.
  keys <- vapply(occurrences, function(x) x$pair$pair_uid, "")
  tasks <- vapply(occurrences, `[[`, "", "task_id")
  questions <- vapply(occurrences, `[[`, "", "question_key")
  request_ids <- vapply(occurrences, function(x) x$identity$request_uid, "")
  attempt_ids <- vapply(occurrences, function(x) x$identity$attempt_id, "")
  presentation_ids <- vapply(occurrences, `[[`, "", "presentation_id")
  reversal_ids <- vapply(occurrences, function(x) x$pair$reversal_group, "")
  repetitions <- vapply(schedule$wires, function(x) {
    paste(x$source_presentation_id, x$repetition_index, sep = "\n")
  }, "")
  presentations <- paste(repetitions, vapply(schedule$wires, `[[`, FALSE, "is_reversal"), sep = "\n")
  reversal_groups <- vapply(schedule$wires, function(x) x[["reversal_group"]] %||% NA_character_, "")
  bijection <- function(x, y) {
    length(unique(x)) == length(unique(y)) && length(unique(x)) == length(unique(paste(x, y, sep = "\n")))
  }
  requests <- rle(request_ids)
  if (anyDuplicated(keys) || anyDuplicated(tasks) || anyDuplicated(questions) ||
      anyDuplicated(requests$values) || length(requests$values) != source$initial_transport_count ||
      !bijection(request_ids, attempt_ids) ||
      length(unique(paste(request_ids, presentation_ids, sep = "\n"))) != length(requests$values) ||
      length(unique(presentation_ids)) != source$presentation_count ||
      !bijection(presentations, presentation_ids) || !bijection(repetitions, reversal_ids) ||
      !bijection(reversal_groups[!is.na(reversal_groups)], reversal_ids[!is.na(reversal_groups)])) fail()
  schedule$keys <- keys
  schedule$occurrences <- occurrences
  schedule$ordinals <- sequence(requests$lengths) - 1L
  schedule
}
