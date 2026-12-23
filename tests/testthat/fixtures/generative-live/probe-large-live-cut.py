"""Build a deterministic, credential-free comparative cut for the R scale test."""

import hashlib
import json
import sys
from contextlib import ExitStack
from pathlib import Path


def digest(data):
    return hashlib.sha256(data).hexdigest()


def encoded(value, *, sorted_keys=False):
    return json.dumps(value, ensure_ascii=False, sort_keys=sorted_keys,
                      separators=(",", ":")).encode("utf-8")


def identity(kind, index):
    return digest(f"{kind}:{index}".encode("ascii"))


def pair(index):
    base, position = divmod(index - 1, 3)
    left = base % 1000
    right = (base * 37 + 21 + base // 1000) % 1000
    if left == right:
        right = (right + 1) % 1000
    original = [f"{left + 1:04}", f"{right + 1:04}"]
    row = dict(schema_version=1, pair_id=f"pair-{base:05}", pair_uid=f"{index:06}",
               left_item_id=original[0], right_item_id=original[1],
               trait_id=f"criterion-{base % 13 + 1:02}", original_order=original,
               presented_order=original[::-1] if position == 1 else original)
    if position:
        row["source_pair_uid"] = f"{base * 3 + 1:06}"
    row.update(reversal_group=f"group-{base:05}", repetition_index=int(position == 2),
               is_reversal=position == 1)
    return row


def write_records(path, records):
    with path.open("wb") as stream:
        for row in records:
            stream.write(encoded(row) + b"\n")


def file_digest(path):
    with path.open("rb") as stream:
        value = hashlib.sha256()
        for block in iter(lambda: stream.read(256 * 1024), b""):
            value.update(block)
        return value.hexdigest()


def artifact(path, run_directory):
    sha = file_digest(path)
    size = path.stat().st_size
    relative = f"objects/{sha[:2]}/{sha}"
    target = run_directory / relative
    target.parent.mkdir(parents=True, exist_ok=True)
    path.rename(target)
    return dict(path=target.as_posix(), relative_path=relative, sha256=sha, byte_length=size)


def main(root):
    count = 100_000
    mode = "bulk_live"
    run_id = "synthetic-large-comparative"
    route = dict(provider="openai", endpoint="responses", model="gpt-6-luna")
    run_directory = root / "runs" / digest(run_id.encode())
    cut_directory = run_directory / "bulk-provenance"
    cut_directory.mkdir(parents=True)
    schedule = root / "pairs.jsonl"
    write_records(schedule, (pair(i) for i in range(1, count + 1)))
    specification = root / "specification.json"
    write_records(specification, [dict(schema_version=3, task_kind="pairwise", **route)])
    specification_entry = artifact(specification, run_directory)
    del specification_entry["path"]
    manifest_path = run_directory / "manifest.json"
    write_records(manifest_path, [dict(
        kind="executable_run_manifest", run_id=run_id, task_kind="pairwise",
        schema_version=4, run_spec_version=3, initial_transport_count=count,
        initial_transport_sha256=identity("offline-transport", 0),
        execution=dict(mode=mode, grouping="independent"),
        specification=dict(specification_entry, schema_version=1, media_type="application/octet-stream"),
        sources=[dict(schema_version=1, role="pair", format="jsonl", record_count=count,
                      raw_sha256=file_digest(schedule), byte_length=schedule.stat().st_size)],
    )])
    seal = file_digest(manifest_path)
    names = ("occurrences.jsonl", "physical.jsonl", "results.jsonl")
    result_rows = 0
    with ExitStack() as files:
        occurrences, physical, results = [
            files.enter_context((root / name).open("wb")) for name in names
        ]
        for index in range(count, 0, -1):
            row = pair(index)
            row.setdefault("source_pair_uid", None)
            task, request, attempt = (identity(name, index) for name in ("task", "request", "attempt"))
            occurrences.write(encoded(dict(schema_version=1, pair=row, task_id=task,
                                           request_uid=request)) + b"\n")
            uncertain = index == count - 1
            refusal = index == count
            winner = None if refusal else row["original_order"][int(index % 3 == 0)]
            status = "refused" if refusal else "complete"
            error_kind = "provider_refusal" if refusal else None
            submission = identity("submission", index)
            observation = None if uncertain else identity("observation", index)
            result_sha = None
            if not uncertain:
                result = dict(row, run_id=run_id, task_kind="pairwise", mode=mode,
                              manifest_sha256=seal, request_uid=request, task_id=task,
                              attempt_id=attempt, status=status, error_kind=error_kind,
                              winner_id=winner, tie=False, allow_ties=False,
                              confidence=None, p_left=None, p_right=None, p_tie=None,
                              probability_sum_tolerance=None, explanation=None)
                results.write(encoded(result) + b"\n")
                result_sha = digest(encoded([1, "normalized-result", result], sorted_keys=True))
                result_rows += 1
            ids = dict(run_id=run_id, request_uid=request, attempt_id=attempt,
                       submission_id=submission, observation_id=observation)
            usage = dict(schema_version=1, **ids, provider=route["provider"], endpoint=route["endpoint"],
                         requested_model=route["model"], definitive_failure_id=None,
                         invocation_kind="managed_bulk_live",
                         observation_kind="invocation" if uncertain else "refusal" if refusal else "response",
                         usage_source="unknown" if uncertain else "openai.responses.usage",
                         input_tokens=None if uncertain else 20,
                         output_tokens=None if uncertain or refusal else 10,
                         total_tokens=None if uncertain or refusal else 30)
            physical.write(encoded(dict(schema_version=1, **ids, attempt_number=1,
                authorization_id=None, attempt_state="uncertain" if uncertain else "normalized",
                submission_state="uncertain" if uncertain else "resolved",
                certainty="unknown" if uncertain else "accepted",
                payload_sha256=identity("payload", index), selected_usage=usage, reservation=None,
                members=[dict(schema_version=1, task_id=task, result_seq=None if uncertain else index,
                              result_sha256=result_sha)])) + b"\n")

    companions = []
    for name in names[:2]:
        record = artifact(root / name, run_directory)
        del record["path"]
        companions.append(dict(name=name, schema_version=1, rows=count,
                               artifact=dict(record, schema_version=1, media_type="application/x-ndjson")))
    export = artifact(root / names[2], run_directory)
    del export["relative_path"]
    bundle_id = identity("fixture-cut", 0)
    cut_path = cut_directory / f"{bundle_id}.json"
    cut = dict(schema_version=1, normalized_result_schema=1, kind="generative_bulk_live",
               run_id=run_id, bundle_id=bundle_id, source_manifest_sha256=seal,
               event_high_water_mark=count * 3, result_high_water_mark=count,
               usage_high_water_mark=count, files=companions)
    write_records(cut_path, [cut])
    write_records(root / "fixture.json", [dict(
        seal=seal, run_id=run_id, comparisons=count, rows=result_rows,
        provenance=dict(run_id=run_id, data=dict(bundle_id=bundle_id,
                        manifest_path=cut_path.as_posix(), manifest=cut)),
        results=dict(run_id=run_id, run_status="partial", artifacts=dict(export=export["path"]),
                     data=dict(export_id=identity("fixture-export", 0), format="jsonl", view="canonical",
                               row_count=result_rows, result_high_water_mark=count,
                               incomplete_source=True, files=[export])),
    )])


if __name__ == "__main__":
    main(Path(sys.argv[1]).resolve())
