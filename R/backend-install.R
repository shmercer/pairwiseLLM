# Maintained in JudgmentLLM, scripts/r-release/backend-install.R.
# The coordinated R packages ship identical copies.

judgment_release <- function() {
  root <- environmentName(environment(judgment_release))
  path <- system.file("backend-release.json", package = root)
  if (!nzchar(path)) return(NULL)
  jsonlite::fromJSON(path, simplifyVector = FALSE)
}

judgment_hash <- function(path) {
  digest::digest(path, algo = "sha256", file = TRUE, serialize = FALSE)
}

judgment_platform <- function() {
  arch <- function(value) {
    if (tolower(value) %in% c("amd64", "x86_64", "x64")) "x86_64"
    else if (tolower(value) %in% c("aarch64", "arm64")) "arm64"
    else tolower(value)
  }
  os <- unname(Sys.info()[["sysname"]])
  r_arch <- arch(R.version$arch)
  native <- arch(unname(Sys.info()[["machine"]]))
  if (os == "Darwin") {
    arm <- processx::run("/usr/sbin/sysctl", c("-n", "hw.optional.arm64"),
                        error_on_status = FALSE, timeout = 5)
    if (identical(trimws(arm$stdout), "1")) native <- "arm64"
  }
  if (os == "Windows") {
    native <- arch(Sys.getenv("PROCESSOR_ARCHITEW6432",
                              unset = Sys.getenv("PROCESSOR_ARCHITECTURE", unset = native)))
  }
  target <- switch(os, Linux = "linux", Darwin = "macos", Windows = "windows", "unsupported")
  if (os == "Linux") {
    glibc <- file.exists("/usr/bin/getconf") &&
      grepl("^glibc ", processx::run("/usr/bin/getconf", "GNU_LIBC_VERSION",
                                   timeout = 5, error_on_status = FALSE)$stdout)
    if (!glibc) target <- "unsupported"
  }
  target <- paste(target, native, sep = "-")
  list(target = target, native = native, r = r_arch,
       supported = identical(native, r_arch) &&
         target %in% c("linux-x86_64", "windows-x86_64", "macos-x86_64", "macos-arm64"))
}

judgment_install_root <- function() {
  file.path(tools::R_user_dir("judgmentllm", "data"), "installations")
}

judgment_windows_protect <- function(path) {
  powershell <- file.path(Sys.getenv("SystemRoot"), "System32", "WindowsPowerShell",
                          "v1.0", "powershell.exe")
  command <- paste(
    "$ErrorActionPreference = 'Stop'",
    "$path = $env:JUDGMENT_INSTALL_ROOT",
    "$item = Get-Item -Force -LiteralPath $path",
    "for ($part = $item; $null -ne $part; $part = $part.Parent) {",
    "  if ($part.Attributes -band [IO.FileAttributes]::ReparsePoint) { exit 2 }",
    "}",
    "$me = [Security.Principal.WindowsIdentity]::GetCurrent().User",
    "$acl = Get-Acl -LiteralPath $path",
    "if ($acl.GetOwner([Security.Principal.SecurityIdentifier]) -ne $me) { exit 2 }",
    "$acl.SetAccessRuleProtection($true, $false)",
    "foreach ($ace in $acl.GetAccessRules($true, $false, [Security.Principal.SecurityIdentifier])) {",
    "  $acl.RemoveAccessRuleSpecific($ace)",
    "}",
    "$rule = [Security.AccessControl.FileSystemAccessRule]::new(",
    "  $me, 'FullControl', 'ContainerInherit,ObjectInherit', 'None', 'Allow')",
    "$acl.AddAccessRule($rule)",
    "Set-Acl -LiteralPath $path -AclObject $acl",
    sep = "\n"
  )
  result <- processx::run(powershell, c("-NoLogo", "-NoProfile", "-NonInteractive", "-Command", command),
                          env = c(SystemRoot = Sys.getenv("SystemRoot"),
                                  JUDGMENT_INSTALL_ROOT = as.character(fs::path_abs(path))),
                          timeout = 15, error_on_status = FALSE)
  if (result$status != 0L) stop("Could not secure the private JudgmentLLM folder.", call. = FALSE)
}

judgment_private_path <- function(path, private = path, final_file = FALSE,
                                  require_private = TRUE) {
  path <- as.character(fs::path_abs(path))
  private <- as.character(fs::path_abs(private))
  if (.Platform$OS.type == "windows") {
    powershell <- file.path(Sys.getenv("SystemRoot"), "System32", "WindowsPowerShell",
                            "v1.0", "powershell.exe")
    if (!file.exists(powershell)) return(FALSE)
    command <- paste(
      "$ErrorActionPreference = 'Stop'",
      "$me = [Security.Principal.WindowsIdentity]::GetCurrent().User.Value",
      "$allowed = @($me, 'S-1-5-18', 'S-1-5-32-544')",
      "$path = $env:JUDGMENT_CHECK_PATH",
      "$private = $env:JUDGMENT_CHECK_PRIVATE",
      "$leaf = $true",
      "while ($path) {",
      "  $item = Get-Item -Force -LiteralPath $path",
      "  if ($item.Attributes -band [IO.FileAttributes]::ReparsePoint) { exit 2 }",
      "  if ((!$leaf -or $env:JUDGMENT_CHECK_FILE -eq 'no') -and !$item.PSIsContainer) { exit 2 }",
      "  if ($leaf -and $env:JUDGMENT_CHECK_FILE -eq 'yes' -and $item.PSIsContainer) { exit 2 }",
      "  if ($path.TrimEnd('\\').StartsWith($private.TrimEnd('\\') + '\\',",
      "      [StringComparison]::OrdinalIgnoreCase) -or $path -eq $private) {",
      "    $acl = Get-Acl -LiteralPath $path",
      "    $owner = $acl.GetOwner([Security.Principal.SecurityIdentifier]).Value",
      "    if ($owner -notin $allowed -or ($env:JUDGMENT_CHECK_STRICT -eq 'yes' -and $owner -ne $me)) { exit 2 }",
      "    foreach ($ace in $acl.GetAccessRules($true, $true, [Security.Principal.SecurityIdentifier])) {",
      "      if ($ace.AccessControlType -eq 'Allow' -and $ace.IdentityReference.Value -notin $allowed -and",
      "          ($env:JUDGMENT_CHECK_STRICT -eq 'yes' -or ($ace.FileSystemRights -band [Security.AccessControl.FileSystemRights]'WriteData,AppendData,WriteExtendedAttributes,WriteAttributes,Delete,ChangePermissions,TakeOwnership'))) { exit 2 }",
      "    }",
      "  }",
      "  $leaf = $false",
      "  $path = [IO.Path]::GetDirectoryName($path)",
      "}",
      sep = "\n"
    )
    result <- processx::run(
      powershell, c("-NoLogo", "-NoProfile", "-NonInteractive", "-Command", command),
      env = c(SystemRoot = Sys.getenv("SystemRoot"), JUDGMENT_CHECK_PATH = as.character(path),
              JUDGMENT_CHECK_PRIVATE = as.character(private),
              JUDGMENT_CHECK_STRICT = if (require_private) "yes" else "no",
              JUDGMENT_CHECK_FILE = if (final_file) "yes" else "no"),
      timeout = 15, error_on_status = FALSE
    )
    return(identical(result$status, 0L))
  }
  user <- unname(Sys.info()[["effective_user"]])
  expected <- if (final_file) "file" else "directory"
  is_private <- require_private
  repeat {
    info <- fs::file_info(path, follow = FALSE, fail = FALSE)
    if (is.na(info$type) || info$type != expected || !info$user %in% c(user, "root")) return(FALSE)
    mode <- as.integer(info$permissions)
    sticky_root <- info$user == "root" && bitwAnd(mode, 512L) != 0L
    if (bitwAnd(mode, 18L) != 0L && !sticky_root) return(FALSE)
    if (is_private && (info$user != user || bitwAnd(mode, 63L) != 0L)) return(FALSE)
    if (identical(path, private)) is_private <- FALSE
    parent <- as.character(fs::path_dir(path))
    if (identical(path, parent)) return(!is_private)
    path <- parent
    expected <- "directory"
  }
}

judgment_trusted_legacy <- function(console) {
  if (.Platform$OS.type == "windows") {
    return(judgment_private_path(console, console, final_file = TRUE, require_private = FALSE))
  }
  judgment_private_path(console, final_file = TRUE, require_private = FALSE)
}

judgment_console <- function(generation) {
  if (.Platform$OS.type == "windows") file.path(generation, "env", "Scripts", "judgmentllm.exe")
  else file.path(generation, "env", "bin", "judgmentllm")
}

judgment_registered_consoles <- function(root = judgment_install_root()) {
  if (!dir.exists(root) || !judgment_private_path(root)) return(character())
  candidates <- list.dirs(root, full.names = TRUE, recursive = FALSE)
  preferred <- judgment_release()$payload_sha256
  verified <- lapply(candidates, function(generation) {
    record <- file.path(generation, "complete.json")
    console <- judgment_console(generation)
    if (!file.exists(record) || !file.exists(console) ||
        !judgment_private_path(record, root, final_file = TRUE) ||
        !judgment_private_path(console, root, final_file = TRUE) ||
        file.info(record)$size > 8192) return(NULL)
    evidence <- tryCatch(jsonlite::fromJSON(record), error = function(e) NULL)
    if (!identical(evidence$schema_version, 1L) ||
        !identical(evidence$generation, basename(generation)) ||
        !identical(evidence$console_sha256, judgment_hash(console))) return(NULL)
    list(console = console, preferred = identical(evidence$payload_sha256, preferred))
  })
  verified <- Filter(Negate(is.null), verified)
  ordered <- order(vapply(verified, `[[`, logical(1L), "preferred"), decreasing = TRUE)
  vapply(verified[ordered], `[[`, "", "console")
}

judgment_download <- function(url, destination, size) {
  if (!grepl("^https://[^/?#]+/[^?#]+$", url) || grepl("^https://[^/]*@", url)) {
    stop("Use a versioned HTTPS backend release URL.", call. = FALSE)
  }
  connection <- file(destination, "wb")
  on.exit(close(connection), add = TRUE)
  received <- 0
  handle <- curl::new_handle(
    connecttimeout = 20L, timeout = 600L, maxredirs = 5L,
    protocols = 2L, redir_protocols = 2L, failonerror = TRUE,
    netrc = 0L, httpauth = 0L
  )
  curl::curl_fetch_stream(url, function(bytes) {
    received <<- received + length(bytes)
    if (received > size) stop("Download exceeded the verified asset size.", call. = FALSE)
    writeBin(bytes, connection)
  }, handle = handle)
  if (received != size) stop("Download did not match the verified asset size.", call. = FALSE)
}

judgment_bootstrap_env <- function() {
  c(PATH = if (.Platform$OS.type == "windows") file.path(Sys.getenv("SystemRoot"), "System32")
    else "/usr/bin:/bin",
    if (.Platform$OS.type == "windows") c(SystemRoot = Sys.getenv("SystemRoot"),
                                         TEMP = tempdir(), TMP = tempdir()),
    PYTHONDONTWRITEBYTECODE = "1", PYTHONNOUSERSITE = "1",
    PIP_CONFIG_FILE = if (.Platform$OS.type == "windows") "NUL" else "/dev/null",
    PIP_NO_INDEX = "1")
}

judgment_installed_identity <- function(console, release, kit) {
  result <- processx::run(console, c("installed-identity", "--managed", "--json"),
                          env = judgment_bootstrap_env(), timeout = 30, error_on_status = FALSE)
  reply <- tryCatch(jsonlite::fromJSON(result$stdout), error = function(e) NULL)
  evidence <- reply$data
  if (result$status != 0L || !identical(reply$status, "ok") ||
      !identical(evidence$package_version, release$backend_version) ||
      !identical(evidence$package_payload_sha256, release$payload_sha256) ||
      !identical(evidence$managed_runtime_profile_id, kit$runtime_profile)) return(NULL)
  evidence
}

#' Install the shared JudgmentLLM backend
#'
#' Install the compatible runtime and backend once for this user. Both R packages
#' discover the same installation. The operation does not use provider credentials.
#' @param bundle Optional path to the local release asset for an offline installation.
#' @param release_url Optional versioned HTTPS origin for the same pinned assets.
#' @return Invisibly, installation status, version, and verified runtime identity.
#' @seealso [check_setup()] to check this installation in a fresh R session.
#' @family installed backend
#' @export
install_backend <- function(bundle = NULL, release_url = NULL) {
  platform <- judgment_platform()
  if (!platform$supported) stop("Use native R on a supported JudgmentLLM platform.", call. = FALSE)
  release <- judgment_release()
  kit <- release$platforms[[platform$target]]
  if (is.null(kit)) stop("This R build has no pinned backend asset for your platform.", call. = FALSE)
  if (!is.null(bundle) && !is.null(release_url)) stop("Supply a bundle or an HTTPS origin.", call. = FALSE)
  root <- judgment_install_root()
  created <- dir.create(root, recursive = TRUE, mode = "0700", showWarnings = FALSE)
  if (created && .Platform$OS.type == "windows") judgment_windows_protect(root)
  if (!judgment_private_path(root)) stop("The per-user JudgmentLLM folder must be private.", call. = FALSE)
  lock_path <- file.path(root, ".install.lock")
  if (fs::is_link(lock_path)) stop("The installation lock is redirected.", call. = FALSE)
  lock <- filelock::lock(lock_path, timeout = 600000)
  if (is.null(lock)) stop("Another backend installation is still running. Try again later.", call. = FALSE)
  on.exit(filelock::unlock(lock), add = TRUE)
  for (console in judgment_registered_consoles(root)) {
    identity <- tryCatch(judgment_installed_identity(console, release, kit), error = function(e) NULL)
    if (!is.null(identity)) {
      message("Compatible JudgmentLLM installation already available.")
      return(invisible(list(status = "reused", version = release$backend_version, identity = identity)))
    }
  }
  generation <- tempfile(paste0("backend-", substr(release$payload_sha256, 1L, 12L), "-"), tmpdir = root)
  dir.create(generation, mode = "0700")
  if (!judgment_private_path(generation, root)) stop("Could not create a private installation folder.", call. = FALSE)
  archive <- file.path(generation, "bundle.zip")
  on.exit(unlink(archive), add = TRUE)
  message("Checking the JudgmentLLM release for ", platform$target, ".")
  if (is.null(bundle)) {
    if (is.null(release_url)) release_url <- release$release_url
    judgment_download(paste0(sub("/+$", "", release_url), "/", kit$asset), archive, kit$bytes)
  } else {
    if (!file.exists(bundle) || is.na(file.info(bundle)$size) ||
        file.info(bundle)$size != kit$bytes || !file.copy(bundle, archive)) {
      stop("Choose the pinned offline bundle for your platform.", call. = FALSE)
    }
  }
  if (file.info(archive)$size != kit$bytes || !identical(judgment_hash(archive), kit$sha256)) {
    stop("The backend asset failed integrity verification.", call. = FALSE)
  }
  names <- utils::unzip(archive, list = TRUE)$Name
  safe <- !grepl("^/|\\\\|:|(^|/)\\.\\.?(/|$)|//|[[:cntrl:]]", names)
  compared <- if (platform$target == "linux-x86_64") names else tolower(names)
  if (!length(names) || !all(safe) || anyDuplicated(compared) ||
      !kit$interpreter %in% names) stop("The backend archive has invalid contents.", call. = FALSE)
  utils::unzip(archive, exdir = generation)
  interpreter <- file.path(generation, kit$interpreter)
  if (.Platform$OS.type != "windows") {
    Sys.chmod(list.files(generation, recursive = TRUE, full.names = TRUE, all.files = TRUE), "0600")
    Sys.chmod(interpreter, "0700")
  }
  installer <- switch(platform$target,
                      "windows-x86_64" = "install_windows.py", "linux-x86_64" = "install_linux.py",
                      "install_macos.py")
  message("Installing the verified backend locally.")
  result <- processx::run(interpreter, c("-I", file.path(generation, installer),
    file.path(generation, "wheels", "manifest.json"), file.path(generation, "env")),
    env = judgment_bootstrap_env(), error_on_status = FALSE, timeout = 600)
  if (result$status != 0L) stop("Backend installation failed. ", trimws(result$stderr), call. = FALSE)
  console <- judgment_console(generation)
  if (.Platform$OS.type != "windows") {
    Sys.chmod(fs::dir_ls(file.path(generation, "env"), recurse = TRUE, type = "directory"), "0700")
    Sys.chmod(console, "0700")
  }
  identity <- judgment_installed_identity(console, release, kit)
  if (is.null(identity)) stop("Installed runtime or backend identity failed verification.", call. = FALSE)
  unlink(c(archive, file.path(generation, "wheels")), recursive = TRUE)
  temporary <- file.path(generation, "complete.tmp")
  jsonlite::write_json(list(schema_version = 1L, generation = basename(generation),
    console_sha256 = judgment_hash(console), payload_sha256 = release$payload_sha256,
    asset_sha256 = kit$sha256, identity = identity), temporary, auto_unbox = TRUE)
  if (.Platform$OS.type != "windows") Sys.chmod(temporary, "0600")
  if (!file.rename(temporary, file.path(generation, "complete.json"))) {
    stop("Could not activate the verified backend. Run install_backend() again.", call. = FALSE)
  }
  message("JudgmentLLM installed for both R packages. Run check_setup() next.")
  invisible(list(status = "installed", version = release$backend_version, identity = identity))
}
