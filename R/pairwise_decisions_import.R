#' Import an OpenAI Decisions comparative result cut
#'
#' @param pairs The original scientific schedule, in the desired output order.
#'   For V4 `pairs` input use the table supplied to [write_pairwise_pairs()].
#'   For V4 `pair_presentations` input supply the expanded schedule with the same
#'   columns and a character `source_presentation_id` column. Each row must
#'   give the source member's `source_pair_uid`, zero-based `repetition_index`
#'   and `is_reversal`. Its distinct R `pair_uid` identifies the occurrence
#'   in the returned views. Keep the scheduled presentation order for every row.
#' @param run_id Character JudgmentLLM run ID.
#' @param store Path to the local JudgmentLLM store.
#' @param source_manifest_sha256 SHA-256 of the executable manifest recorded
#'   when associating the original scientific schedule with the backend run.
#' @param executable Installed console path for [pairwisellm_backend()].
#' @return A list with `mapping_version`, `provenance`, `audit`, `scientific`
#'   and `model`. Audit holds physical attempts, linked question dispositions,
#'   and all canonical results. Scientific rows follow the R schedule. Model
#'   rows include exact presented IDs and the selected attempt and question for
#'   [build_bt_data()]. Filter to one criterion before fitting its model.
#' @details Uses the pinned console's local provenance and canonical result
#'   exports at the same result high-water mark. It verifies file commitments
#'   and joins the comparison, question and physical attempt by identity.
#'   Usage and cost remain in the physical audit. For expanded grouped schedules
#'   the seal binds the run and the observed memberships verify individual
#'   rows. Occurrences without public question evidence remain missing.
#'   The legacy choice rule requires the supplied winner, two probabilities
#'   and independent confidence. A competing probability greater than the
#'   winner's by more than `1e-8` excludes the outcome. Equal probabilities with
#'   an explicit winner still yield a binary result. Missing-confidence Choice
#'   evidence remains invalid and is retained in the audit with its omitted or
#'   null state. Ambiguous or unreconciled attempts block scientific selection.
#' @seealso [write_pairwise_pairs()], [build_bt_data()]
#' @export
import_pairwise_decisions_results <- function(pairs, run_id, store, source_manifest_sha256,
                                              executable = NULL) {
  schedule <- pairwise_decisions_schedule(pairs)
  run_id <- pairwise_value(run_id, "id", "run_id")
  store <- pairwise_base_dir(store)
  seal <- source_manifest_sha256
  if (!pairwise_sha256(seal)) {
    pairwise_config_error("source_manifest_sha256", "supply the SHA-256 of the executable manifest")
  }
  backend <- pairwisellm_backend(executable)
  schemas <- backend$schemas
  args <- c(paste0("--run=", run_id), paste0("--store=", store), "--json")
  query <- function(command, extra = character()) {
    pairwise_batch_query(backend, c("results", command), c(args, extra), run_id,
                         pairwise_decisions_error)
  }
  report <- query("provenance")
  cut <- pairwise_decisions_bundle(report$data, schemas, store, run_id, seal)
  source <- pairwise_decisions_source(cut, schedule, schemas, run_id, seal)
  high <- cut$manifest$result_high_water_mark
  export <- query("export", c("--format=jsonl", "--view=canonical",
                             paste0("--high-water-mark=", format(high, scientific = FALSE, trim = TRUE))))
  canonical <- pairwise_decisions_export(export, cut$directory, store, high)
  physical <- pairwise_decisions_companion(cut, "physical.jsonl")
  questions <- pairwise_decisions_companion(cut, "questions.jsonl")
  mapped <- pairwise_decisions_map(pairs, schedule, source, questions, physical, canonical,
                                   schemas, run_id, seal)
  list(mapping_version = 1L,
       provenance = list(backend_version = backend$version, compatibility_pin = read_backend_pin()$backend,
                         run_id = run_id, store = store, source_manifest_sha256 = seal,
                         run_status = export$run_status, source = source,
                         manifest_path = report$data$manifest_path, manifest = cut$manifest,
                         canonical_export = export$data),
       audit = mapped$audit, scientific = mapped$scientific, model = mapped$model)
}

pairwise_decisions_error <- function(part) {
  stop(errorCondition(
    sprintf("Could not verify the JudgmentLLM OpenAI Decisions %s.", part),
    class = "pairwisellm_unverified_decisions_import"
  ))
}

pairwise_decisions_schedule <- function(pairs) {
  if (!is.data.frame(pairs)) pairwise_config_error("pairs", "supply a data frame")
  grouped <- "source_presentation_id" %in% names(pairs)
  presentations <- pairs[["source_presentation_id"]]
  pairs[["source_presentation_id"]] <- NULL
  check_pairwise_pairs_table(pairs)
  columns <- as.list(pairs)
  wires <- lapply(seq_len(nrow(pairs)), function(i) {
    row <- pairwise_pair_wire(lapply(columns, `[[`, i))
    if (grouped) {
      row$source_presentation_id <- pairwise_value(presentations[[i]], "id", "source_presentation_id")
      if (is.null(row$source_pair_uid) || is.null(row$repetition_index) || is.null(row$is_reversal)) {
        pairwise_config_error("pairs", "grouped Decisions require source member and schedule lineage")
      }
    }
    row
  })
  keys <- vapply(wires, pairwise_decisions_occurrence, "", grouped = grouped)
  if (anyDuplicated(keys)) pairwise_config_error("pairs", "supply distinct Decisions occurrences")
  list(wires = wires, keys = keys, grouped = grouped)
}

pairwise_decisions_occurrence <- function(pair, grouped, source = pair[["source_presentation_id"]]) {
  if (!grouped) return(if (pairwise_id(pair[["pair_uid"]])) pair$pair_uid else NA_character_)
  if (!pairwise_id(source) || !pairwise_id(pair[["source_pair_uid"]]) ||
      !pairwise_batch_count(pair[["repetition_index"]]) ||
      pair$repetition_index > .Machine$integer.max ||
      !is.logical(pair[["is_reversal"]]) || length(pair$is_reversal) != 1L ||
      is.na(pair$is_reversal)) return(NA_character_)
  # Encode the tuple so IDs with punctuation cannot alias another occurrence.
  pairwise_encode_json(list(source, pair[["source_pair_uid"]], as.integer(pair[["repetition_index"]]),
                            pair[["is_reversal"]]))
}

pairwise_decisions_bundle <- function(data, schemas, store, run_id, seal) {
  fail <- function() pairwise_decisions_error("provenance cut")
  m <- data[["manifest"]]
  cuts <- c("result_high_water_mark", "usage_high_water_mark", "event_high_water_mark")
  versions <- c("physical_row_version", "question_row_version", "normalized_result_schema")
  if (!backend_json_object(m) || !identical(data[["provenance_report_version"]], schemas$decisions_report) ||
      !identical(m[["schema_version"]], 1L) ||
      !identical(m[["provenance_manifest_version"]], schemas$decisions_manifest) ||
      !identical(unname(m[versions]), list(schemas$decisions_physical, schemas$decisions_question,
                                          schemas$normalized_result)) ||
      !identical(m[["run_id"]], run_id) || !identical(m[["source_manifest_sha256"]], seal) ||
      !all(vapply(cuts, function(k) pairwise_batch_count(m[[k]]), logical(1L))) ||
      !pairwise_sha256(m[["bundle_id"]]) || !identical(data[["bundle_id"]], m$bundle_id) ||
      !pairwise_batch_array(m[["files"]]) || !pairwise_string(data[["manifest_path"]])) fail()
  path <- pairwise_path(data$manifest_path, "manifest_path")
  prefix <- paste0(sub("/$", "", store), "/runs/")
  suffix <- paste0("/decisions-provenance/", m$bundle_id, ".json")
  if (!startsWith(path, prefix) || !endsWith(path, suffix)) fail()
  directory <- substr(path, 1L, nchar(path) - nchar(suffix))
  if (!pairwise_sha256(substring(directory, nchar(prefix) + 1L))) fail()
  # The manifest on disk and the CLI envelope must describe the same cut.
  sorted <- function(x) {
    if (!is.list(x)) return(x)
    if (!is.null(names(x))) x <- x[order(names(x), method = "radix")]
    lapply(x, sorted)
  }
  if (!identical(sorted(pairwise_decisions_read_manifest(path)), sorted(m))) fail()
  list(manifest = m, directory = directory)
}

pairwise_decisions_read_manifest <- function(path, seal = NULL) {
  bytes <- pairwise_batch_read_bytes(path, 8L * 1024L * 1024L, archive = FALSE)
  if (!length(bytes) || length(bytes) > 8L * 1024L * 1024L || any(bytes == as.raw(0L)) ||
      (!is.null(seal) && !pairwise_batch_matches_sha(bytes, seal))) {
    pairwise_decisions_error("manifest bytes")
  }
  line <- rawToChar(bytes)
  Encoding(line) <- "UTF-8"
  pairwise_jsonl_record(line)
}

pairwise_decisions_source <- function(cut, schedule, schemas, run_id, seal) {
  m <- pairwise_decisions_read_manifest(paste0(cut$directory, "/manifest.json"), seal)
  if (!backend_json_object(m) || !identical(m[["kind"]], "executable_run_manifest") ||
      !identical(m[["schema_version"]], schemas$decisions_executable) ||
      !identical(m[["run_spec_version"]], 4L) || !identical(m[["task_kind"]], "pairwise") ||
      !identical(m[["run_id"]], run_id) || !identical(m[["allow_ties"]], FALSE) ||
      !backend_json_object(m[["generation"]]) || !backend_json_object(m[["execution"]]) ||
      !identical(m$generation[["provider"]], "openai") ||
      !identical(m$generation[["endpoint"]], "decisions") ||
      !pairwise_id(m$generation[["model"]]) || !identical(m$execution[["mode"]], "live") ||
      !identical(m[["service_identity"]], "openai.decisions.v1") ||
      !pairwise_batch_array(m[["sources"]])) pairwise_decisions_error("V4 live route")
  fail <- function() pairwise_decisions_error("schedule commitment")
  role <- if (schedule$grouped) "pair_presentations" else "pair"
  sources <- Filter(function(x) backend_json_object(x) && identical(x[["role"]], role), m$sources)
  if (length(sources) != 1L || !identical(m[["logical_task_count"]], length(schedule$wires)) ||
      !backend_json_object(cut$manifest[["totals"]]) ||
      !identical(cut$manifest$totals[["logical_tasks"]], m$logical_task_count)) fail()
  source <- sources[[1L]]
  if (!identical(source[["schema_version"]], 1L) || !pairwise_sha256(source[["raw_sha256"]]) ||
      !pairwise_batch_count(source[["record_count"]])) fail()
  if (schedule$grouped) {
    ids <- unique(vapply(schedule$wires, `[[`, "", "source_presentation_id"))
    if (!identical(source[["presentation_source_commitment_version"]], 1L) ||
        length(ids) != source$record_count) fail()
  } else {
    bytes <- charToRaw(paste(vapply(schedule$wires, pairwise_jsonl_line, ""), collapse = ""))
    if (!identical(source[["format"]], "jsonl") || source$record_count != length(schedule$wires) ||
        !isTRUE(source[["byte_length"]] == length(bytes)) ||
        !pairwise_batch_matches_sha(bytes, source$raw_sha256)) fail()
  }
  list(requested_model = m$generation$model, role = role, raw_sha256 = source$raw_sha256)
}

pairwise_decisions_companion <- function(cut, name) {
  fail <- function() pairwise_decisions_error("provenance companion")
  entries <- Filter(function(x) backend_json_object(x) && identical(x[["name"]], name),
                    cut$manifest$files)
  if (length(entries) != 1L || !identical(entries[[1L]][["schema_version"]], 1L)) fail()
  entry <- entries[[1L]]
  a <- entry[["artifact"]]
  if (!backend_json_object(a) || !identical(a[["schema_version"]], 1L) ||
      !identical(a[["media_type"]], "application/x-ndjson") || !pairwise_sha256(a[["sha256"]]) ||
      !identical(a[["relative_path"]], pairwise_decisions_object_path(a$sha256))) fail()
  lapply(pairwise_decisions_lines(paste0(cut$directory, "/", a$relative_path),
                                 a, entry[["rows"]], fail), pairwise_jsonl_record)
}

pairwise_decisions_object_path <- function(digest) {
  paste0("objects/", substr(digest, 1L, 2L), "/", digest)
}

pairwise_decisions_export <- function(report, directory, store, high) {
  fail <- function() pairwise_decisions_error("canonical result export")
  data <- report$data
  files <- data[["files"]]
  if (!identical(data[["format"]], "jsonl") || !identical(data[["view"]], "canonical") ||
      !identical(data[["result_high_water_mark"]], high) || !pairwise_sha256(data[["export_id"]]) ||
      !identical(pairwise_path(report$artifacts[["store"]], "store"), store) ||
      !identical(pairwise_path(report$artifacts[["run_directory"]], "run_directory"), directory) ||
      !pairwise_batch_array(files) || length(files) != 1L || !backend_json_object(files[[1L]])) fail()
  a <- files[[1L]]
  if (!pairwise_sha256(a[["sha256"]]) || !pairwise_string(a[["path"]]) ||
      !identical(a$path, report$artifacts[["export"]])) fail()
  path <- pairwise_path(a$path, "export")
  if (!identical(path, paste0(directory, "/", pairwise_decisions_object_path(a$sha256)))) fail()
  lines <- pairwise_decisions_lines(path, a, data[["row_count"]], fail)
  rows <- lapply(lines, pairwise_jsonl_record)
  hashes <- vapply(seq_along(lines), function(i) pairwise_decisions_result_hash(lines[[i]], rows[[i]]), "")
  list(rows = rows, hashes = hashes)
}

pairwise_decisions_lines <- function(path, artifact, rows, fail) {
  size <- artifact[["byte_length"]]
  if (!pairwise_batch_count(size) || size >= .Machine$integer.max || !pairwise_batch_count(rows)) fail()
  bytes <- pairwise_batch_read_bytes(path, size, archive = FALSE)
  pairwise_verified_jsonl(bytes, size, artifact$sha256, rows, fail)
}

pairwise_decisions_result_hash <- function(line, row = pairwise_jsonl_record(line)) {
  # Pairwise normalized schema 1 has scalar fields and two string order arrays.
  # Sort the field tokens and remove JSON separators' spaces, retaining the
  # original numeric and string spellings for the public semantic digest.
  quoted <- r"{\"(?:[^\"\\]|\\.)*\"}"
  token <- paste0(quoted, '|[a-z]+|-?[0-9]+(?:\\.[0-9]+)?(?:[eE][+-]?[0-9]+)?|[][,:{}]')
  tokens <- regmatches(line, gregexpr(token, line, perl = TRUE, useBytes = TRUE))[[1L]]
  if (!backend_json_object(row) || !length(tokens)) return(NA_character_)
  starts <- which(tokens == ":") - 1L
  keys <- names(row)
  if (!identical(tokens[starts], paste0('"', keys, '"'))) return(NA_character_)
  ends <- c(starts[-1L] - 2L, length(tokens) - 1L)
  fields <- vapply(seq_along(starts), function(i) {
    paste0(tokens[seq.int(starts[i], ends[i])], collapse = "")
  }, "")
  canonical <- paste0('[1,"normalized-result",{', paste(fields[order(keys, method = "radix")],
                                                         collapse = ","), '}]')
  Encoding(canonical) <- "UTF-8"
  paste0(openssl::sha256(charToRaw(canonical)))
}

pairwise_decisions_field <- function(rows, get) {
  vapply(rows, function(row) {
    value <- if (backend_json_object(row)) get(row)
    if (pairwise_id(value)) value else NA_character_
  }, "")
}

pairwise_decisions_identity <- function(identity, run_id) {
  backend_json_object(identity) && identical(identity[["schema_version"]], 1L) &&
    identical(identity[["identity_version"]], 1L) && identical(identity[["run_id"]], run_id) &&
    all(vapply(c("request_uid", "attempt_id", "submission_id", "correlation_id"),
               function(k) pairwise_id(identity[[k]]), logical(1L)))
}

pairwise_decisions_question <- function(q, physical, expected, grouped, source, run_id) {
  question <- q[["question"]]
  if (!backend_json_object(question) || !backend_json_object(question[["pair"]])) return(FALSE)
  pair <- question$pair
  fields <- c("pair_id", "trait_id", "left_item_id", "right_item_id", "original_order", "presented_order",
              "source_pair_uid", "repetition_index", "is_reversal")
  if (!grouped || !is.null(expected[["reversal_group"]])) fields <- c(fields, "reversal_group")
  if (grouped) {
    if (!identical(q[["source_presentation_id"]], expected$source_presentation_id) ||
        !identical(q[["source_record_id"]], expected$source_presentation_id) ||
        !pairwise_id(q[["presentation_id"]])) return(FALSE)
  } else if (!identical(q[["source_record_id"]], expected$pair_uid) ||
             !identical(pair[["pair_uid"]], expected$pair_uid) ||
             !is.null(q[["source_presentation_id"]])) return(FALSE)
  expected$repetition_index <- as.integer(expected[["repetition_index"]] %||% 0L)
  expected$is_reversal <- expected[["is_reversal"]] %||% FALSE

  pairwise_decisions_identity(q[["identity"]], run_id) &&
    pairwise_batch_same(q, physical, c("identity", "observation_id", "shared_input_sha256")) &&
    identical(q[["requested_model"]], source$requested_model) &&
    pairwise_sha256(q[["shared_input_sha256"]]) && pairwise_sha256(question[["question_sha256"]]) &&
    identical(question[["schema_version"]], 1L) && identical(question[["kind"]], "choice") &&
    pairwise_id(question[["key"]]) && pairwise_id(question[["task_id"]]) &&
    pairwise_batch_count(question[["ordinal"]]) &&
    identical(pair[["schema_version"]], 1L) && pairwise_id(pair[["pair_uid"]]) &&
    identical(question[["trait_id"]], pair[["trait_id"]]) && pairwise_batch_same(pair, expected, fields)
}

pairwise_decisions_result <- function(row, hash, q, seal, schema) {
  question <- q$question
  pair <- question$pair
  fields <- c("pair_uid", "pair_id", "trait_id", "left_item_id", "right_item_id", "original_order",
              "presented_order", "source_pair_uid", "repetition_index", "is_reversal", "reversal_group")
  backend_json_object(row) && identical(row[["schema_version"]], schema) &&
    identical(row[["task_kind"]], "pairwise") && identical(row[["mode"]], "live") &&
    identical(row[["provider"]], "openai") && identical(row[["endpoint"]], "decisions") &&
    identical(row[["manifest_sha256"]], seal) && identical(row[["model"]], q$requested_model) &&
    identical(row[["task_id"]], question$task_id) &&
    pairwise_batch_same(row, q$identity, c("run_id", "request_uid", "attempt_id")) &&
    pairwise_batch_same(row, pair, fields) && pairwise_string(q[["status"]]) &&
    identical(row[["status"]], q$status) &&
    q$status %in% c("complete", "invalid", "refused", "errored", "cancelled") &&
    pairwise_sha256(q[["normalized_result_sha256"]]) && identical(hash, q$normalized_result_sha256)
}

pairwise_decisions_answer <- function(answer, key, physical, failure) {
  if (!backend_json_object(answer) || !identical(answer[["schema_version"]], 1L) ||
      !identical(answer[["key"]], key) || !identical(answer[["answer_type"]], "choice")) return(FALSE)
  ordinals <- answer[["answer_ordinals"]]
  validation <- physical[["validation"]]
  response <- physical[["complete_response_evidence"]]
  fields <- c("run_id", "request_uid", "attempt_id", "submission_id", "correlation_id")
  if (!pairwise_batch_array(ordinals) || length(ordinals) != 1L ||
      !pairwise_batch_count(ordinals[[1L]]) || !pairwise_id(physical[["observation_id"]]) ||
      !backend_json_object(response) ||
      !identical(response[["protocol"]], "openai-decisions-production-v1") ||
      !identical(response[["acceptance_evidence_version"]], 2L) ||
      !pairwise_batch_same(response, physical$identity, fields) ||
      !identical(response[["payload_sha256"]], physical[["payload_sha256"]]) ||
      !backend_json_object(validation) || !backend_json_object(validation[["identity"]]) ||
      !pairwise_batch_same(validation$identity, physical$identity, setdiff(fields, "correlation_id")) ||
      !identical(validation[["correlation_id"]], physical$identity$correlation_id) ||
      !identical(validation$identity[["observation_id"]], physical$observation_id) ||
      !identical(validation[["commitment_sha256"]], physical[["commitment_sha256"]]) ||
      !identical(validation[["original_sha256"]], response[["response_sha256"]]) ||
      !identical(validation[["recognizable"]], TRUE) ||
      !pairwise_batch_array(validation[["members"]])) return(FALSE)
  members <- Filter(function(x) backend_json_object(x) && identical(x[["key"]], key), validation$members)
  length(members) == 1L && identical(members[[1L]][["schema_version"]], 1L) &&
    pairwise_batch_same(members[[1L]], answer, c("answer_ordinals", "answer_type")) &&
    identical(members[[1L]][["failure"]], failure)
}

pairwise_decisions_outcome <- function(row, question, physical, schemas) {
  out <- list(disposition = row$status, winner_id = NA_character_, confidence = NA_real_,
              confidence_state = NA_character_, p_first = NA_real_, p_second = NA_real_,
              p_left = NA_real_, p_right = NA_real_)
  malformed <- out
  malformed$disposition <- "malformed"
  if (!identical(row[["tie"]], FALSE) || !identical(row[["allow_ties"]], FALSE) ||
      !is.null(row[["p_tie"]])) return(malformed)
  answer <- question[["answer"]]
  evidence <- if (backend_json_object(answer)) answer[["choice_evidence"]]
  complete <- identical(row$status, "complete")
  if (!complete && is.null(evidence)) return(out)
  if (!pairwise_decisions_answer(answer, question$question$key, physical, row[["error_kind"]])) {
    return(malformed)
  }

  to_presented <- match(row$presented_order, row$original_order)
  winner <- row[["winner_id"]]
  probabilities <- list(row[["p_left"]], row[["p_right"]])[to_presented]
  confidence <- row[["confidence"]]
  state <- "reported"
  if (!is.null(evidence)) {
    if (!identical(row$status, "invalid") || !identical(row[["error_kind"]], "invalid_output") ||
        !all(vapply(c("winner_id", "p_left", "p_right", "confidence"), function(k) is.null(row[[k]]),
                    logical(1L))) ||
        !backend_json_object(evidence) ||
        !identical(evidence[["choice_evidence_version"]], schemas$decisions_choice_evidence) ||
        !"confidence" %in% names(evidence) || !is.null(evidence[["confidence"]]) ||
        !pairwise_string(evidence[["confidence_state"]]) ||
        !evidence$confidence_state %in% c("omitted", "null")) return(malformed)
    winner <- evidence[["winner_id"]]
    probabilities <- evidence[["probabilities"]]
    state <- evidence$confidence_state
  } else if (!is.null(row[["error_kind"]])) return(malformed)

  position <- if (pairwise_id(winner)) match(winner, row$presented_order) else NA_integer_
  probability <- function(p) pairwise_number(p) && p >= 0 && p <= 1
  if (is.na(position) || !pairwise_batch_array(probabilities) || length(probabilities) != 2L ||
      !all(vapply(probabilities, probability, logical(1L)))) return(malformed)
  probs <- as.numeric(unlist(probabilities))
  label <- c("SAMPLE_1", "SAMPLE_2")
  error <- tryCatch({
    .decision_validate_values(label[position], stats::setNames(probs, label), confidence)
    "eligible"
  }, pairwiseLLM_decision_error = function(e) e$error_code)
  if (!complete && !identical(error, "invalid_confidence")) return(malformed)
  out$disposition <- error
  out$winner_id <- winner
  out$confidence_state <- if (complete && is.null(confidence)) NA_character_ else state
  if (pairwise_number(confidence)) out$confidence <- as.numeric(confidence)
  out$p_first <- probs[1L]
  out$p_second <- probs[2L]
  original <- probs[order(to_presented)]
  out$p_left <- original[1L]
  out$p_right <- original[2L]
  out
}

pairwise_decisions_lineage <- function(questions, commitments) {
  parents <- pairwise_decisions_field(questions, function(q) q[["parent_commitment_sha256"]])
  root <- which(is.na(parents))
  if (length(root) != 1L || anyNA(commitments) || anyDuplicated(commitments)) return(FALSE)
  # A verified retry traces through earlier attempts for the same scheduled
  # member to one initial commitment. Walk without relying on export order.
  if (length(parents) == 1L) return(TRUE)
  links <- match(parents, commitments)
  children <- split(seq_along(links), links)
  visited <- root
  next_nodes <- root
  while (length(next_nodes)) {
    next_nodes <- unlist(children[as.character(next_nodes)], use.names = FALSE)
    visited <- c(visited, next_nodes)
  }
  length(visited) == length(questions)
}

pairwise_decisions_map <- function(pairs, schedule, source, questions, physical, canonical,
                                   schemas, run_id, seal) {
  raw <- canonical$rows
  get_id <- function(row, name) {
    identity <- row[["identity"]]
    if (backend_json_object(identity)) identity[[name]]
  }
  get_question <- function(row, name) {
    q <- row[["question"]]
    if (backend_json_object(q)) q[[name]]
  }
  physical_attempt <- pairwise_decisions_field(physical, function(x) get_id(x, "attempt_id"))
  question_attempt <- pairwise_decisions_field(questions, function(x) get_id(x, "attempt_id"))
  task <- pairwise_decisions_field(questions, function(x) get_question(x, "task_id"))
  question_key <- pairwise_decisions_field(questions, function(x) get_question(x, "key"))
  backend_pair <- pairwise_decisions_field(questions, function(x) {
    pair <- get_question(x, "pair")
    if (backend_json_object(pair)) pair[["pair_uid"]]
  })
  result_attempt <- pairwise_decisions_field(raw, function(x) x[["attempt_id"]])
  result_task <- pairwise_decisions_field(raw, function(x) x[["task_id"]])
  version <- function(rows, field, expected) {
    all(vapply(rows, function(x) backend_json_object(x) && identical(x[["schema_version"]], 1L) &&
                 identical(x[[field]], expected), logical(1L)))
  }
  if (!version(physical, "physical_provenance_version", schemas$decisions_physical) ||
      !version(questions, "question_provenance_version", schemas$decisions_question) ||
      anyNA(physical_attempt) || anyDuplicated(physical_attempt) ||
      anyDuplicated(pairwise_decisions_field(physical, function(x) get_id(x, "submission_id"))) ||
      !all(vapply(physical, function(p) pairwise_decisions_identity(p[["identity"]], run_id),
                  logical(1L)))) pairwise_decisions_error("physical or question schema and identity")

  physical_index <- match(question_attempt, physical_attempt)
  # Named vectors of row indices support many criteria per physical request
  # and multiple attempts per criterion. Keys never use the answer's position.
  result_key <- ifelse(is.na(result_attempt) | is.na(result_task), NA_character_,
                       paste(result_attempt, result_task, sep = "\n"))
  member_key <- ifelse(is.na(question_attempt) | is.na(task), NA_character_,
                       paste(question_attempt, task, sep = "\n"))
  by_result <- split(seq_along(raw), result_key)
  by_physical <- split(seq_along(questions), physical_index)
  commitment <- vapply(physical, function(p) {
    if (pairwise_sha256(p[["commitment_sha256"]])) p$commitment_sha256 else NA_character_
  }, "")
  occurrence <- vapply(questions, function(q) {
    pair <- get_question(q, "pair")
    if (!backend_json_object(pair)) return(NA_character_)
    pairwise_decisions_occurrence(pair, schedule$grouped, q[["source_presentation_id"]]) %||% NA_character_
  }, "")
  pair_index <- match(occurrence, schedule$keys)
  # A backend comparison or question may be retried, but it cannot belong
  # to multiple scientific occurrences.
  reused <- function(ids) {
    indices <- split(seq_along(ids), ids)
    names(Filter(function(i) length(unique(pair_index[i])) > 1L, indices))
  }
  ambiguous <- task %in% reused(task) | question_key %in% reused(question_key) |
    backend_pair %in% reused(backend_pair)
  disposition <- rep("identity_mismatch", length(questions))
  result_index <- rep(NA_integer_, length(questions))
  outcomes <- vector("list", length(questions))

  for (group in by_physical) {
    p <- physical[[physical_index[group[1L]]]]
    ordinals <- lapply(questions[group], function(q) get_question(q, "ordinal"))
    answer_ordinals <- unlist(lapply(questions[group], function(q) {
      a <- q[["answer"]]
      if (backend_json_object(a)) a[["answer_ordinals"]]
    }), use.names = FALSE)
    presentations <- pairwise_decisions_field(questions[group], function(q) q[["presentation_id"]])
    if (anyNA(task[group]) || anyNA(question_key[group]) || anyDuplicated(task[group]) ||
        anyDuplicated(question_key[group]) || !all(vapply(ordinals, pairwise_batch_count, logical(1L))) ||
        !setequal(as.numeric(unlist(ordinals)), seq_along(group) - 1L) ||
        anyDuplicated(answer_ordinals) || length(unique(presentations)) != 1L) next
    for (i in group) {
      q <- questions[[i]]
      j <- pair_index[i]
      if (is.na(j) || ambiguous[i] ||
          !pairwise_decisions_question(q, p, schedule$wires[[j]], schedule$grouped,
                                                  source, run_id)) next
      hits <- by_result[[member_key[i]]]
      if (length(hits) > 1L) {
        disposition[i] <- "duplicate_attempt"
      } else if (!length(hits)) {
        disposition[i] <- if (is.null(q[["status"]]) && is.null(q[["normalized_result_sha256"]]) &&
                               is.null(q[["answer"]])) "pending" else "missing_result"
      } else {
        result_index[i] <- hits
        if (!pairwise_decisions_result(raw[[hits]], canonical$hashes[hits], q, seal,
                                       schemas$normalized_result)) next
        outcome <- pairwise_decisions_outcome(raw[[hits]], q, p, schemas)
        outcomes[[i]] <- outcome
        disposition[i] <- outcome$disposition
      }
    }
  }

  # A later retry can select one eligible result, provided the other attempts
  # reconcile and all of them belong to the exact same scheduled question.
  result_disposition <- rep("unknown_question", length(raw))
  result_disposition[is.na(result_key)] <- "malformed"
  linked <- which(!is.na(result_index))
  result_disposition[result_index[linked]] <- disposition[linked]
  duplicates <- lengths(by_result)
  result_disposition[result_key %in% names(duplicates)[duplicates > 1L]] <- "duplicate_attempt"
  orphan <- !seq_along(raw) %in% result_index[linked]
  orphan_backend_pair <- pairwise_decisions_field(raw[orphan], function(x) x[["pair_uid"]])
  orphan_pair <- c(pair_index[match(result_task[orphan], task)],
                   pair_index[match(orphan_backend_pair, backend_pair)])
  if (!schedule$grouped) orphan_pair <- c(orphan_pair, match(orphan_backend_pair, schedule$keys))
  groups <- split(seq_along(questions), pair_index)
  scientific <- tibble::as_tibble(pairs)
  scientific$original_order <- lapply(schedule$wires, function(x) unlist(x$original_order))
  n <- nrow(scientific)
  scientific$status <- rep("missing", n)
  for (name in c("attempt_id", "winner_id", "request_uid", "submission_id", "observation_id",
                 "backend_pair_uid", "task_id", "question_key", "presentation_id")) {
    scientific[[name]] <- rep(NA_character_, n)
  }
  scientific$winner_pos <- rep(NA_integer_, n)
  for (name in c("confidence", "p_left", "p_right", "p_first", "p_second")) {
    scientific[[name]] <- rep(NA_real_, n)
  }
  for (index in names(groups)) {
    i <- as.integer(index)
    group <- groups[[index]]
    status <- disposition[group]
    eligible <- group[status == "eligible"]
    unique_identity <- function(values) length(unique(values)) == 1L
    if (any(status == "duplicate_attempt")) {
      scientific$status[i] <- "duplicate_attempt"
    } else if (length(eligible) > 1L || !unique_identity(task[group]) ||
               !unique_identity(question_key[group]) || !unique_identity(backend_pair[group]) ||
               !pairwise_decisions_lineage(questions[group], commitment[physical_index[group]])) {
      scientific$status[i] <- "conflict"
    } else if (i %in% orphan_pair ||
               any(status %in% c("identity_mismatch", "malformed", "pending", "missing_result"))) {
      scientific$status[i] <- "unresolved"
    } else if (length(eligible) == 1L) {
      q <- questions[[eligible]]
      scientific$status[i] <- "accepted"
      disposition[eligible] <- result_disposition[result_index[eligible]] <- "selected"
      trace <- c(q$identity, list(observation_id = q$observation_id, task_id = q$question$task_id,
                                 question_key = q$question$key, backend_pair_uid = q$question$pair$pair_uid,
                                 presentation_id = q[["presentation_id"]] %||% NA_character_))
      for (field in intersect(names(trace), names(scientific))) scientific[[field]][i] <- trace[[field]]
      values <- outcomes[[eligible]]
      for (field in intersect(names(values), names(scientific))) scientific[[field]][i] <- values[[field]]
      scientific$winner_pos[i] <- match(values$winner_id, scientific$presented_order[[i]])
    } else {
      scientific$status[i] <- if (unique_identity(status)) status[1L] else "unresolved"
    }
  }
  scientific$status[seq_len(n) %in% orphan_pair & scientific$status == "missing"] <- "unresolved"
  disposition[disposition == "eligible"] <- "unresolved_success"
  result_disposition[result_disposition == "eligible"] <- "unresolved_success"
  model <- scientific[scientific$status == "accepted",
                      c("pair_uid", "trait_id", "winner_pos", "attempt_id", "request_uid", "submission_id",
                        "observation_id", "backend_pair_uid", "task_id", "question_key", "presentation_id")]
  accepted <- which(scientific$status == "accepted")
  model$A_id <- vapply(scientific$presented_order[accepted], `[[`, "", 1L)
  model$B_id <- vapply(scientific$presented_order[accepted], `[[`, "", 2L)
  model$better_id <- scientific$winner_id[accepted]
  list(scientific = scientific, model = model,
       audit = list(physical = physical,
                    questions = tibble::tibble(pair_uid = pairs$pair_uid[pair_index], attempt_id = question_attempt,
                                               task_id = task, question_key = question_key, disposition = disposition,
                                               result_index = result_index, evidence = outcomes, record = questions),
                    results = tibble::tibble(attempt_id = result_attempt, task_id = result_task,
                                             disposition = result_disposition, record = raw)))
}
