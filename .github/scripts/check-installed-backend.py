"""Run the focused Linux check with the socket filter used by rubricLLM #8."""

import compileall
import errno
import os
import socket
import subprocess
import sys
import sysconfig
from concurrent.futures import ThreadPoolExecutor
from ctypes import CDLL, Structure, byref, c_char_p, c_int, c_uint, c_uint32, c_uint64, c_void_p
from pathlib import Path


def block_sockets(*, allow_unix=False):
    # The filter is inherited by R, the launcher and the console. Local
    # socketpairs used for subprocess I/O remain available.
    lib = CDLL("libseccomp.so.2")
    lib.seccomp_init.argtypes = [c_uint32]
    lib.seccomp_init.restype = c_void_p
    lib.seccomp_syscall_resolve_name.argtypes = [c_char_p]
    lib.seccomp_rule_add_array.argtypes = [c_void_p, c_uint32, c_int, c_uint, c_void_p]
    lib.seccomp_load.argtypes = [c_void_p]
    lib.seccomp_release.argtypes = [c_void_p]
    lib.seccomp_release.restype = None

    policy = lib.seccomp_init(0x7FFF0000)  # SCMP_ACT_ALLOW
    if not policy:
        raise SystemExit("Could not initialize Linux socket isolation.")
    try:
        deny = 0x00050000 | errno.EPERM  # SCMP_ACT_ERRNO(EPERM)

        class ArgCompare(Structure):
            _fields_ = [
                ("arg", c_uint), ("op", c_int),
                ("datum_a", c_uint64), ("datum_b", c_uint64),
            ]

        not_equal = 1  # SCMP_CMP_NE
        for name in (b"socket", b"socketcall", b"io_uring_setup"):
            number = lib.seccomp_syscall_resolve_name(name)
            # The installed Gemini SDK needs local AF_UNIX subprocess IPC.
            guard = (
                ArgCompare(0, not_equal, socket.AF_UNIX, 0)
                if allow_unix and name == b"socket" else None
            )
            if number == -1 or lib.seccomp_rule_add_array(
                policy, deny, number, int(guard is not None),
                byref(guard) if guard is not None else None,
            ):
                raise SystemExit(f"Could not block {name.decode()} for offline tests.")
        if lib.seccomp_load(policy):
            raise SystemExit("Could not activate Linux socket isolation.")
    finally:
        lib.seccomp_release(policy)

    for family in (socket.AF_INET, socket.AF_INET6):
        try:
            with socket.socket(family):
                raise SystemExit("An IP socket opened during the offline check.")
        except OSError as exc:
            if exc.errno != errno.EPERM:
                raise
    print("Linux socket isolation verified.", flush=True)


if __name__ == "__main__":
    lane = Path(sys.argv[1])
    library = lane / "r-library"
    console = Path(sys.executable).with_name("judgmentllm")
    gemini_preview = Path(sys.argv[2])
    study_console = Path(sys.argv[3])
    for executable in (console, gemini_preview, study_console):
        if not executable.is_file() or not os.access(executable, os.X_OK):
            raise SystemExit(f"The verified wheel must provide an installed console at {executable}.")

    os.chdir(os.environ["HOME"])
    block_sockets()
    # The R launcher disables bytecode writes for each fresh console process.
    # Compile the verified environments once under the same socket filter.
    backend_libraries = [sysconfig.get_path("purelib")]
    for executable in (gemini_preview, study_console):
        backend_libraries.append(subprocess.check_output(
            [executable.with_name("python"), "-IB", "-c", "import sysconfig; print(sysconfig.get_path('purelib'))"],
            text=True,
        ).strip())
    for backend_library in backend_libraries:
        if not compileall.compile_dir(backend_library, quiet=1):
            raise SystemExit("Could not compile the installed backend environment.")
    print("Installed backend bytecode compiled.", flush=True)

    subprocess.run(
        ["R", "CMD", "INSTALL", "--clean", "--install-tests", f"--library={library}", lane / "source"],
        check=True,
    )

    def check_locale(locale):
        session = lane / locale
        home = session / "home"
        home.mkdir(parents=True)
        env = {**os.environ, "LC_ALL": locale, "HOME": str(home), "TMPDIR": str(home)}

        # The imports publish local audit artifacts. Give each locale its own stores.
        live_cuts = session / "live-fixtures"
        print(f"Generating offline live fixtures under {locale}", flush=True)
        subprocess.run(
            [sys.executable, "-IB", lane / "source/scripts/probe-p2-v3-live-cut.py", live_cuts],
            cwd=home,
            env={**env, "LC_ALL": "C.UTF-8"},
            check=True,
        )

        # Load this probe inside the installed console for the offline version check.
        probe = session / "home-probe"
        probe.mkdir()
        (probe / "sitecustomize.py").write_text(
            "from pathlib import Path\n"
            "if Path.home() == Path(__file__).parent.parent / 'home':\n"
            "    print('Private HOME verified', flush=True)\n",
            encoding="utf-8",
        )
        print(f"Focused installed tests under {locale}", flush=True)
        subprocess.run(
            ["Rscript", "--vanilla", "-e", """
                args <- commandArgs(TRUE)
                expected <- normalizePath(file.path(args[1], "pairwiseLLM"), mustWork = TRUE)
                ns <- loadNamespace("pairwiseLLM")
                stopifnot(identical(normalizePath(getNamespaceInfo(ns, "path")), expected))
                backend_env <- get("backend_process_env", envir = ns)
                home <- Sys.getenv("HOME")
                probe_env <- c(PYTHONPATH = args[3])
                testthat::local_mocked_bindings(
                  backend_process_env = function() c(backend_env(), HOME = home, probe_env),
                  .package = "pairwiseLLM"
                )
                launch <- pairwiseLLM:::run_backend_process(args[2], "--version")
                stopifnot(launch$status == 0L, identical(launch$stderr, ""),
                          startsWith(launch$stdout, "Private HOME verified\\n"))
                probe_env <- NULL
                message("Installed console resolved the private HOME under ", args[5L], ".")
                Sys.setenv(PAIRWISELLM_TEST_JUDGMENTLLM = args[2],
                           PAIRWISELLM_TEST_PAIRWISE_BATCH = "true",
                           PAIRWISELLM_TEST_LIVE_CUTS = args[4],
                           PAIRWISELLM_TEST_GEMINI_BATCH_PREVIEW = args[6L],
                           PAIRWISELLM_TEST_GEMINI_BATCH_PREVIEW_OLDER = args[2])
                results <- as.data.frame(testthat::test_package(
                  "pairwiseLLM", filter = "^(005[0-9]|006[01])-",
                  stop_on_failure = TRUE, stop_on_warning = TRUE
                ))
                stopifnot(length(unique(results$file)) == 12L, !any(results$skipped))
                message(sum(results$passed), " assertions in 12 focused installed files under ", args[5L], ".")
            """, library, console, probe, live_cuts, locale, gemini_preview],
            cwd=home,
            env=env,
            check=True,
        )

    with ThreadPoolExecutor(max_workers=2) as workers:
        checks = [workers.submit(check_locale, locale) for locale in ("C", "C.UTF-8")]
        for check in checks:
            check.result()

    study_home = lane / "study-home"
    study_home.mkdir()
    subprocess.run(
        ["Rscript", "--vanilla", "-e", """
            results <- as.data.frame(testthat::test_package(
              "pairwiseLLM", filter = "^0092-", stop_on_failure = TRUE, stop_on_warning = TRUE
            ))
            # The previous and managed consoles are exercised in their own qualified lanes.
            previous <- results$test == "a previous reviewed backend remains ineligible for new sealed synthetic work"
            managed <- results$test == "the installed managed example reopens its export and reuses the original catalog"
            expected_skips <- previous | managed
            stopifnot(nrow(results) >= 8L, sum(previous) == 1L, sum(managed) == 1L,
                      all(results$skipped == expected_skips),
                      all(results$passed[!expected_skips] > 0L))
        """],
        cwd=study_home,
        env={**os.environ, "HOME": str(study_home), "TMPDIR": str(study_home),
             "PAIRWISELLM_TEST_STUDY_DECISIONS": str(study_console)},
        check=True,
    )
