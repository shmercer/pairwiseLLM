"""Exercise the R process transport with local, deterministic output."""

import json
import os
from pathlib import Path
import subprocess
import sys
import time

mode, *args = sys.argv[1:]
if mode == "argv":
    print(json.dumps({"args": args, "sentinel": os.getenv("OPENAI_API_KEY"),
                      "pythonpath": os.getenv("PYTHONPATH")}))
    sys.stderr.buffer.write(b"diagnostic \xc3\xa9\r\n")
    sys.exit(3)
if mode == "output":
    stream = getattr(sys, args[0])
    stream.buffer.write(b"x" * int(args[1]))
elif mode == "invalid":
    sys.stdout.buffer.write(bytes.fromhex(args[0]))
elif mode == "timeout":
    sys.stderr.write("private-timeout-sentinel\n")
    sys.stderr.flush()
    time.sleep(30)
elif mode == "descendant":
    child = subprocess.Popen([sys.executable, "-c", "import time; time.sleep(30)"])
    Path(args[0]).write_text(f"{child.pid}\n", encoding="ascii")
