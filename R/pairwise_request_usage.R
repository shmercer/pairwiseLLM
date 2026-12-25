#' Retrieve physical request usage from an imported comparative cut
#'
#' @param imported A result from [import_pairwise_batch_results()],
#'   [replay_pairwise_batch_results()], [import_pairwise_decisions_results()]
#'   [import_pairwise_decisions_result_cut()], or [read_pairwise_live_run()].
#'   Keep the Batch audit with
#'   `include_audit = TRUE` (the default).
#' @return A tibble in audit order with one row per physical attempt in the
#'   cut, including attempts whose usage is unavailable. Within an import,
#'   join `attempt_id` to `model` or `scientific`, and use the Batch `crosswalk`
#'   or Decisions `audit$questions` to trace attempts across dispositions.
#'   `store`, `run_id` and `bundle_id` identify the source cut when retained.
#'   Grouped scientific rows can share an attempt. Batch members can share a
#'   `submission_id`. Use [pairwise_request_usage_summary()] on the usage
#'   table before joining.
#' @details The accessor uses the verified member receipts or selected physical
#'   usage already in memory. It makes no file or backend calls.
#'   Token counters are numeric. `NA` means unavailable and `0` is a reported
#'   zero. `total_tokens` is the reported total, which can be absent even when
#'   both input and output are present. Counter meanings and overlap depend on
#'   `usage_source` and `semantics_version`. Messages write counters for the
#'   observed 5-minute and 1-hour classes are separate columns within the
#'   aggregate. Use them for pricing rather than adding them to the aggregate.
#'
#'   `reported_cost` and `estimated_cost` are decimal amounts as character
#'   strings with separate currency columns. Missing amounts are `NA` and any
#'   retained estimate has its own columns. The accessor calculates no prices.
#'   Generative cuts also expose `source_manifest_sha256`,
#'   `cut_manifest_sha256`, `pair_uid`, `task_id`, `scientific_slots`,
#'   `attempt_number`, `attempt_state`, `submission_state`, `certainty`,
#'   `observation_kind`, `provider_outcome` and the logical flags `prepared`,
#'   `invoked`, `settled`, `unsuccessful` and `uncertain`. A missing
#'   invocation flag means there is insufficient evidence to tell whether
#'   the request was invoked. A missing unsuccessful flag means the attempt
#'   has no normalized result.
#'
#'   Availability flags describe what the retained metadata establishes.
#'   `screened_response_available` marks a retained screened Batch member or
#'   filtered Decisions replay. `full_response_available` requires a retained
#'   artifact with the original response's digest and byte length.
#'   `visible_output_available` is false for these imports because the audit
#'   does not expose standalone visible output. A false flag means unavailable
#'   from the audit, and can also reflect missing retention evidence. See the
#'   [v1.6.0 output crosswalk by route](https://github.com/shmercer/pairwiseLLM/blob/master/dev/migration/compatibility.md#researcher-output-by-route).
#' @examplesIf FALSE
#' # `cut` is your existing verified Batch or Decisions import.
#' usage <- pairwise_request_usage(cut)
#' usage[c("attempt_id", "input_tokens", "output_tokens", "reported_cost")]
#' model_to_usage <- match(cut$model$attempt_id, usage$attempt_id)
#' @seealso [import_pairwise_batch_results()], [import_pairwise_decisions_result_cut()]
#' @family request usage
#' @export
pairwise_request_usage <- function(imported) {
  audit <- if (is.list(imported)) imported[["audit"]]
  provenance <- if (is.list(imported)) imported[["provenance"]]
  fail <- function() {
    pairwise_config_error("imported",
                          "supply a verified import (include_audit = TRUE for Batch)")
  }
  if (!is.list(audit) || !is.list(provenance)) fail()
  generative <- isTRUE(provenance$mode %in% c("live", "bulk_live")) &&
    is.data.frame(audit$attempts) && is.list(audit$attempts$physical)
  if (is.list(audit[["members"]])) {
    records <- lapply(audit$members, pairwise_batch_usage_record)
  } else if (is.list(audit[["physical"]])) {
    records <- lapply(audit$physical, pairwise_decisions_usage_record)
  } else if (generative) {
    records <- lapply(audit$attempts$physical, pairwise_generative_usage_record)
  } else {
    fail()
  }

  chr <- function(value) if (pairwise_string(value)) value else NA_character_
  field <- function(section, key, read = chr, type = NA_character_) {
    vapply(records, function(record) read(record[[section]][[key]]), type)
  }
  n <- length(records)
  out <- tibble::tibble(
    store = rep(chr(provenance[["store"]]), n),
    run_id = rep(chr(provenance[["run_id"]]), n),
    bundle_id = rep(chr(provenance[["manifest"]][["bundle_id"]]), n),
    request_uid = field("identity", "request_uid"),
    attempt_id = field("identity", "attempt_id"),
    submission_id = field("identity", "submission_id"),
    observation_id = field("identity", "observation_id"),
    member_key = field("identity", "member_key"),
    usage_provider = field("usage", "provider"),
    usage_endpoint = field("usage", "endpoint"),
    requested_model = field("usage", "requested_model"),
    usage_source = field("usage", "usage_source")
  )
  count <- function(value) if (pairwise_batch_count(value)) as.numeric(value) else NA_real_
  for (key in c(pairwise_usage_counters, "semantics_version")) {
    out[[key]] <- field("usage", key, count, NA_real_)
  }
  for (retention in c("5m", "1h")) {
    field_name <- paste0("cache_creation.ephemeral_", retention, "_input_tokens")
    out[[paste0("cache_write_", retention, "_tokens")]] <- vapply(records, function(record) {
      usage <- record[["usage"]]
      if (!identical(usage[["usage_source"]], "anthropic.messages.usage")) return(NA_real_)
      rows <- Filter(function(row) identical(row[["field"]], field_name), usage[["breakdown"]])
      if (!length(rows)) return(NA_real_)
      value <- rows[[1L]][["value"]]
      if (length(rows) != 1L || !pairwise_batch_count(value) ||
          (!is.null(usage[["cache_write_tokens"]]) && value > usage[["cache_write_tokens"]])) fail()
      as.numeric(value)
    }, numeric(1))
  }
  for (key in c("reported_cost", "estimated_cost")) {
    out[[key]] <- field("usage", key, function(cost) chr(cost[["amount"]]))
    out[[paste0(key, "_currency")]] <- field("usage", key, function(cost) chr(cost[["currency"]]))
  }
  out$estimated_cost_source <- field("usage", "estimated_cost", function(cost) chr(cost[["pricing_source"]]))
  out$estimated_cost_pricing_date <- field("usage", "estimated_cost", function(cost) chr(cost[["pricing_date"]]))
  out$visible_output_available <- rep(FALSE, n)
  out$screened_response_available <- vapply(records, `[[`, logical(1L), "screened")
  out$full_response_available <- vapply(records, `[[`, logical(1L), "full")
  if (generative) {
    attempts <- audit$attempts
    physical <- attempts$physical
    out$source_manifest_sha256 <- rep(chr(provenance$manifest[["source_manifest_sha256"]]), n)
    out$cut_manifest_sha256 <- rep(chr(provenance[["manifest_sha256"]]), n)
    out$pair_uid <- attempts$pair_uid
    out$task_id <- attempts$task_id
    out$scientific_slots <- rep(1L, n)
    out$attempt_number <- attempts$attempt_number
    out$attempt_state <- attempts$attempt_state
    out$submission_state <- vapply(physical, function(x) chr(x[["submission_state"]]), "")
    out$certainty <- attempts$certainty
    out$observation_kind <- field("usage", "observation_kind")
    out$provider_outcome <- field("usage", "provider_outcome")
    out$prepared <- rep(TRUE, n)
    out$invoked <- rep(NA, n)
    known_unsent <- out$attempt_state %in% c("prepared", "claimed") |
      out$certainty %in% "not_started"
    out$invoked[known_unsent] <- FALSE
    out$invoked[!is.na(out$observation_kind) | out$certainty %in% "accepted"] <- TRUE
    out$settled <- out$attempt_state %in% c("normalized", "not_submitted", "errored", "cancelled")
    out$uncertain <- out$attempt_state == "uncertain" | out$certainty %in% "unknown"
    result_index <- match(out$attempt_id, audit$results$attempt_id)
    disposition <- audit$results$disposition[result_index]
    out$unsuccessful <- rep(NA, n)
    out$unsuccessful[!is.na(result_index)] <- disposition[!is.na(result_index)] %in%
      c("invalid", "refused", "errored", "cancelled")
    # Fill route and requested model from the independently verified
    # preparation seal when usage is unavailable.
    route_fields <- c(provider = "usage_provider", endpoint = "usage_endpoint", model = "requested_model")
    for (key in names(route_fields)) {
      name <- route_fields[[key]]
      out[[name]][is.na(out[[name]])] <- chr(provenance[[key]])
    }
  }
  out
}

pairwise_usage_counters <- c("input_tokens", "output_tokens", "total_tokens",
                             "reasoning_tokens", "cache_read_tokens", "cache_write_tokens")

#' Summarize physical request usage for one comparative cut
#'
#' @param usage The unjoined table from [pairwise_request_usage()] for one
#'   verified comparative import. Keep `run_id` and `attempt_id` on every
#'   nonempty row.
#' @return A list with `n_attempts`, a `tokens` tibble, separate
#'   `reported_charges` and `estimated_charges` tibbles, and a
#'   `charge_coverage` tibble. For each token counter, `known_total` sums the
#'   values from attempts reporting that counter and is `NA` when none do.
#'   `n_attempts_reporting` and `n_attempts_missing` show coverage within
#'   the saved cut, including partial, multi-job and retry cuts. Accepted
#'   dispatch counts, total billed usage and invoice coverage require
#'   separate evidence. A known total of zero and a partial sum both retain
#'   their coverage counts.
#'   `total_tokens` uses the provider's total counter. Cache and reasoning
#'   counters can overlap other counters.
#'
#'   The charge tables count attempts by exact decimal amount and currency
#'   without converting or adding amounts. Charge coverage counts attempts
#'   with and without both fields, separately for reported and estimated
#'   charges.
#' @details Each physical attempt contributes once, even if it produced
#'   multiple scientific rows or its usage is identical to another attempt's.
#'   The summary checks `run_id` and `attempt_id` for missing or duplicate
#'   identities. For generative cuts it checks these identities within each
#'   retained `store`. Use the unjoined table before expanding it
#'   against scientific rows. Use one saved cut because different cuts of
#'   the same run can contain the same attempts.
#' @examplesIf FALSE
#' # Reopen the named cut using its saved Batch reference and original pairs.
#' cut <- import_pairwise_batch_results(pairs, reference = reference, result_cut = saved_cut)
#' usage <- pairwise_request_usage(cut)
#' pairwise_request_usage_summary(usage)
#' @family request usage
#' @seealso [pairwise_request_usage()]
#' @export
pairwise_request_usage_summary <- function(usage) {
  cost_fields <- c("reported_cost", "estimated_cost")
  required <- c(pairwise_usage_counters, cost_fields, paste0(cost_fields, "_currency"))
  if (!is.data.frame(usage) || !all(required %in% names(usage))) {
    pairwise_config_error("usage", "supply the unjoined table from pairwise_request_usage()")
  }

  n_attempts <- nrow(usage)
  if (n_attempts > 0L) {
    keys <- c("run_id", "attempt_id")
    source <- "Supply the unjoined table from pairwise_request_usage() for one saved cut"
    if (!all(keys %in% names(usage)) ||
        !all(vapply(usage[keys], function(ids) {
          is.character(ids) && all(vapply(ids, pairwise_id, logical(1L)))
        }, logical(1L)))) {
      pairwise_config_error("usage", paste("Every row needs a run_id and attempt_id.", source))
    }
    if (all(c("store", "cut_manifest_sha256") %in% names(usage))) keys <- c("store", keys)
    if (anyDuplicated(usage[keys])) {
      pairwise_config_error("usage", paste("Found a duplicate physical attempt (run_id and attempt_id).", source))
    }
  }

  counters <- usage[pairwise_usage_counters]
  reporting <- colSums(!is.na(counters))
  known_total <- colSums(counters, na.rm = TRUE)
  known_total[reporting == 0L] <- NA_real_
  tokens <- tibble::tibble(
    counter = pairwise_usage_counters,
    known_total = unname(known_total),
    n_attempts_reporting = unname(reporting),
    n_attempts_missing = unname(n_attempts - reporting)
  )

  charge_counts <- function(field) {
    charges <- tibble::tibble(amount = usage[[field]],
                              currency = usage[[paste0(field, "_currency")]])
    known <- !is.na(charges$amount) & !is.na(charges$currency)
    groups <- vctrs::vec_group_loc(charges[known, ])
    groups$key$n_attempts <- lengths(groups$loc)
    groups$key
  }
  reported <- charge_counts("reported_cost")
  estimated <- charge_counts("estimated_cost")
  known_charges <- c(sum(reported$n_attempts), sum(estimated$n_attempts))
  list(
    n_attempts = n_attempts,
    tokens = tokens,
    reported_charges = reported,
    estimated_charges = estimated,
    charge_coverage = tibble::tibble(
      charge = c("reported", "estimated"),
      n_attempts_reporting = known_charges,
      n_attempts_missing = n_attempts - known_charges
    )
  )
}

pairwise_batch_usage_record <- function(member) {
  prepared <- member[["preparation"]]
  receipt <- member[["evidence"]]
  identity <- prepared[c("request_uid", "attempt_id", "member_key")]
  request <- c("run_id", "request_uid", "attempt_id")
  if (!is.null(receipt) &&
      pairwise_batch_same(receipt[["identity"]], prepared, request) &&
      identical(receipt[["member_key"]], prepared[["member_key"]])) {
    identity <- c(identity, receipt$identity[c("submission_id", "observation_id")])
    usage <- receipt[["usage"]]
    if (!pairwise_batch_same(usage, receipt$identity, c(request, "submission_id", "observation_id"))) {
      usage <- NULL
    }
  } else {
    receipt <- usage <- NULL
  }
  retained <- receipt[["retained"]]
  disposition <- receipt[["disposition"]]
  list(identity = identity, usage = usage,
       screened = pairwise_usage_has_artifact(retained) &&
         isTRUE(disposition %in% c("exact", "redacted")),
       full = identical(disposition, "exact") && pairwise_usage_original(retained, receipt[["original"]]))
}

pairwise_decisions_usage_record <- function(physical) {
  identity <- c(physical[["identity"]], list(observation_id = physical[["observation_id"]]))
  kind <- physical[["retained_kind"]]
  retained <- physical[["retained_response"]]
  list(identity = identity,
       usage = if (pairwise_decisions_physical_usage(physical)) physical[["selected_usage"]],
       screened = identical(kind, "filtered_replay") && pairwise_usage_has_artifact(retained),
       full = identical(kind, "original") && pairwise_usage_original(retained, physical[["original_response"]]))
}

pairwise_generative_usage_record <- function(physical) {
  fields <- c("run_id", "request_uid", "attempt_id", "submission_id", "observation_id")
  identity <- physical[fields]
  usage <- physical$selected_usage
  if (!pairwise_batch_same(usage, identity, fields)) usage <- NULL
  list(identity = identity, usage = usage, screened = FALSE, full = FALSE)
}

pairwise_usage_original <- function(retained, original) {
  pairwise_usage_has_artifact(retained) &&
    pairwise_batch_same(retained, original, c("sha256", "byte_length"))
}

pairwise_usage_has_artifact <- function(artifact) {
  pairwise_id(artifact[["relative_path"]]) && pairwise_sha256(artifact[["sha256"]]) &&
    pairwise_batch_count(artifact[["byte_length"]])
}
