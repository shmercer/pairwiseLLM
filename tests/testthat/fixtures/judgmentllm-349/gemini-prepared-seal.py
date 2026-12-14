"""Read local synthetic Gemini Batch member and input artifact commitments."""

import json
import sys
from pathlib import Path

from judgmentllm.preparation import open_prepared_run
from judgmentllm.preparation.batch import iter_verified_batch_shards

store = Path(sys.argv[1])
with open_prepared_run("preview", store=store) as run:
    ((shard, members),) = iter_verified_batch_shards(run.repository, run.manifest)
    print(
        json.dumps(
            {
                "input": shard.input.model_dump(mode="json"),
                "members": [member.model_dump(mode="json") for member in members],
            }
        )
    )
