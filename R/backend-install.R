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
  recognized <- identical(native, r_arch) &&
    target %in% c("linux-x86_64", "windows-x86_64", "macos-x86_64", "macos-arm64")
  list(target = target, native = native, r = r_arch, recognized = recognized,
       asset_available = recognized && !is.null(judgment_release()$platforms[[target]]))
}

judgment_install_root <- function() {
  file.path(tools::R_user_dir("judgmentllm", "data"), "installations")
}

judgment_windows_location <- function(path) {
  path <- chartr("/", "\\", path.expand(path))
  if (!grepl("^[A-Za-z]:\\\\", path) ||
      grepl("(^|\\\\)\\.{1,2}(\\\\|$)|(^|\\\\)[^\\\\]*[. ](\\\\|$)", path) ||
      grepl(":", substring(path, 3L), fixed = TRUE)) return(NULL)
  path
}

judgment_windows_access <- function(path, private = path, final_file = FALSE, strict = TRUE,
                                    operation = "check", chain = FALSE) {
  path <- judgment_windows_location(path)
  private <- judgment_windows_location(private)
  if (is.null(path) || is.null(private)) return(FALSE)
  powershell <- file.path(Sys.getenv("SystemRoot"), "System32", "WindowsPowerShell",
                          "v1.0", "powershell.exe")
  if (!file.exists(powershell)) return(FALSE)
  command <- paste(
    "$ErrorActionPreference = 'Stop'",
    "$me = [Security.Principal.WindowsIdentity]::GetCurrent().User",
    "$sid = [Security.Principal.SecurityIdentifier]",
    "$allowed = @($me.Value, 'S-1-5-18', 'S-1-5-32-544', 'S-1-5-80-956008885-3418522649-1831038044-1853292631-2271478464')",
    "$strict = $env:JUDGMENT_CHECK_STRICT -eq 'yes'",
    "$private = [IO.Path]::GetFullPath($env:JUDGMENT_CHECK_PRIVATE).TrimEnd('\\')",
    "$path = [IO.Path]::GetFullPath($env:JUDGMENT_CHECK_PATH)",
    "$operation = $env:JUDGMENT_CHECK_OPERATION",
    "$replace = [Security.AccessControl.FileSystemRights]::Delete -bor [Security.AccessControl.FileSystemRights]::DeleteSubdirectoriesAndFiles -bor [Security.AccessControl.FileSystemRights]::ChangePermissions -bor [Security.AccessControl.FileSystemRights]::TakeOwnership -bor [Security.AccessControl.FileSystemRights]::WriteAttributes -bor [Security.AccessControl.FileSystemRights]::WriteExtendedAttributes",
    "$write = $replace -bor [Security.AccessControl.FileSystemRights]::WriteData -bor [Security.AccessControl.FileSystemRights]::AppendData",
    "function Inspect($name, $directory, $subtree) {",
    "  $attrs = [IO.File]::GetAttributes($name)",
    "  if (($attrs -band [IO.FileAttributes]::ReparsePoint) -or",
    "      [bool]($attrs -band [IO.FileAttributes]::Directory) -ne $directory) { throw 'Untrusted file type' }",
    "  $acl = if ($directory) { [IO.Directory]::GetAccessControl($name) } else { [IO.File]::GetAccessControl($name) }",
    "  $owner = $acl.GetOwner($sid).Value",
    "  $inside = $name.TrimEnd('\\') -eq $private -or",
    "    $name.StartsWith($private + '\\', [StringComparison]::OrdinalIgnoreCase)",
    "  if ($owner -notin $allowed -or ($inside -and $strict -and $owner -ne $me.Value)) { throw 'Untrusted owner' }",
    "  $raw = [Security.AccessControl.RawSecurityDescriptor]::new($acl.GetSecurityDescriptorBinaryForm(), 0)",
    "  if ($null -eq $raw.DiscretionaryAcl) { throw 'Missing DACL' }",
    "  foreach ($ace in $acl.GetAccessRules($true, $true, $sid)) {",
    # Owner Rights applies to the owner already verified above. CPython uses
    # this ACE when creating a Windows directory with mode 0700.
    "    if ($ace.AccessControlType -ne 'Allow' -or $ace.IdentityReference.Value -in ($allowed + 'S-1-3-4') -or",
    "        ($ace.PropagationFlags -band [Security.AccessControl.PropagationFlags]::InheritOnly)) { continue }",
    "    $rights = if ($subtree -or !$directory -or $inside) { $write } else { $replace }",
    "    if (($inside -and $strict) -or ($ace.FileSystemRights -band $rights)) { throw 'Untrusted DACL' }",
    "  }",
    "}",
    "function VerifyPath($selected, $file, $create) {",
    "  $parts = [Collections.Generic.Stack[string]]::new()",
    "  for ($item = $selected; $item; $item = [IO.Path]::GetDirectoryName($item)) { $parts.Push($item) }",
    "  while ($parts.Count) {",
    "    $item = $parts.Pop()",
    "    $directory = $parts.Count -gt 0 -or !$file",
    "    if ($create -and ![IO.Directory]::Exists($item) -and ![IO.File]::Exists($item)) {",
    "      $acl = [Security.AccessControl.DirectorySecurity]::new()",
    "      $acl.SetAccessRuleProtection($true, $false)",
    "      $acl.SetOwner($me)",
    "      $rule = [Security.AccessControl.FileSystemAccessRule]::new(",
    "        $me, 'FullControl', 'ContainerInherit,ObjectInherit', 'None', 'Allow')",
    "      $acl.AddAccessRule($rule)",
    "      [void][IO.Directory]::CreateDirectory($item, $acl)",
    "    }",
    "    Inspect $item $directory $false",
    "  }",
    "}",
    "function VerifyTree($root) {",
    "  VerifyPath $root $false $false",
    "  Inspect $root $true $true",
    "  $dirs = [Collections.Generic.Stack[string]]::new()",
    "  $dirs.Push($root)",
    "  while ($dirs.Count) {",
    "    foreach ($member in [IO.Directory]::EnumerateFileSystemEntries($dirs.Pop())) {",
    "      $dir = [bool]([IO.File]::GetAttributes($member) -band [IO.FileAttributes]::Directory)",
    "      Inspect $member $dir $true",
    "      if ($dir) { $dirs.Push($member) }",
    "    }",
    "  }",
    "}",
    "if ($operation -eq 'root') { VerifyPath $path $false $true; exit 0 }",
    "if ($operation -eq 'tree') { VerifyTree $path; exit 0 }",
    "if ($operation -eq 'lock') {",
    "  VerifyPath ([IO.Path]::GetDirectoryName($path)) $false $false",
    "  try { [IO.File]::Open($path, 'CreateNew').Dispose() } catch [IO.IOException] {",
    "    if (![IO.File]::Exists($path)) { throw }",
    "  }",
    "  VerifyPath $path $true $false; exit 0",
    "}",
    "VerifyPath $path ($env:JUDGMENT_CHECK_FILE -eq 'yes') $false",
    "if ($env:JUDGMENT_CHECK_CHAIN -eq 'yes') {",
    "  $scripts = [IO.Path]::GetDirectoryName($path)",
    "  if ([IO.Path]::GetFileName($scripts) -ne 'Scripts') { throw 'Unknown console layout' }",
    "  $envRoot = [IO.Path]::GetDirectoryName($scripts)",
    "  if ($strict) { VerifyTree $private } else { VerifyTree $envRoot }",
    "  $cfg = [IO.Path]::Combine($envRoot, 'pyvenv.cfg')",
    "  $interpreterHome = $envRoot",
    "  if ([IO.File]::Exists($cfg)) {",
    "    $homes = @([IO.File]::ReadLines($cfg) | Where-Object { $_ -match '^home\\s*=' })",
    "    if ($homes.Count -ne 1) { throw 'Unknown interpreter home' }",
    "    $interpreterHome = ($homes[0] -split '=', 2)[1].Trim()",
    "    if ($interpreterHome -notmatch '^[A-Za-z]:\\\\' -or $interpreterHome -match '(^|[\\\\/])\\.{1,2}([\\\\/]|$)') { throw 'Untrusted interpreter home' }",
    "    $interpreterHome = [IO.Path]::GetFullPath($interpreterHome)",
    "  }",
    "  if ($strict -and !$interpreterHome.StartsWith($private + '\\', [StringComparison]::OrdinalIgnoreCase)) { throw 'Interpreter outside install' }",
    "  if (!$strict -and $interpreterHome -ne $envRoot) { VerifyTree $interpreterHome }",
    "  VerifyPath ([IO.Path]::Combine($interpreterHome, 'python.exe')) $true $false",
    "}",
    sep = "\n"
  )
  result <- tryCatch(processx::run(
    powershell, c("-NoLogo", "-NoProfile", "-NonInteractive", "-Command", command),
    env = c(SystemRoot = Sys.getenv("SystemRoot"), JUDGMENT_CHECK_PATH = path,
            JUDGMENT_CHECK_PRIVATE = private, JUDGMENT_CHECK_STRICT = if (strict) "yes" else "no",
            JUDGMENT_CHECK_FILE = if (final_file) "yes" else "no",
            JUDGMENT_CHECK_OPERATION = operation, JUDGMENT_CHECK_CHAIN = if (chain) "yes" else "no"),
    timeout = if (chain || operation == "tree") 120 else 15, error_on_status = FALSE
  ), error = function(e) NULL)
  identical(result$status, 0L)
}

# Keep POSIX filesystem bytes intact even when the R locale is ASCII.
# fs needs a bytes label. Base filesystem calls need an unmarked string.
judgment_posix_path <- function(path, for_fs = FALSE) {
  latin1 <- which(Encoding(path) == "latin1")
  if (length(latin1)) {
    native <- iconv(path[latin1], from = "latin1", to = "", mark = FALSE)
    path[latin1] <- ifelse(is.na(native), enc2utf8(path[latin1]), native)
  }
  Encoding(path) <- if (for_fs) "bytes" else "unknown"
  path
}

judgment_path_info <- function(path, follow = FALSE) {
  if (.Platform$OS.type == "unix") path <- judgment_posix_path(path, for_fs = TRUE)
  fs::file_info(path, fail = FALSE, follow = follow)
}

judgment_private_path <- function(path, private = path, final_file = FALSE,
                                  require_private = TRUE) {
  if (.Platform$OS.type == "windows") {
    return(judgment_windows_access(path, private, final_file, require_private))
  }
  is.null(judgment_untrusted_posix_path(path, private, final_file, require_private))
}

judgment_untrusted_posix_path <- function(path, private = path, final_file = FALSE,
                                          require_private = TRUE) {
  path <- judgment_posix_path(as.character(fs::path_abs(judgment_posix_path(path, for_fs = TRUE))))
  private <- judgment_posix_path(as.character(fs::path_abs(judgment_posix_path(private, for_fs = TRUE))))
  user <- unname(Sys.info()[["effective_user"]])
  expected <- if (final_file) "file" else "directory"
  is_private <- require_private
  repeat {
    info <- judgment_path_info(path)
    if (is.na(info$type) || info$type != expected || !info$user %in% c(user, "root")) return(path)
    mode <- as.integer(info$permissions)
    sticky_root <- info$user == "root" && bitwAnd(mode, 512L) != 0L
    if (bitwAnd(mode, 18L) != 0L && !sticky_root) return(path)
    if (is_private && (info$user != user || bitwAnd(mode, 63L) != 0L)) return(path)
    if (identical(path, private)) is_private <- FALSE
    parent <- dirname(path)
    if (identical(path, parent)) return(if (is_private) path else NULL)
    path <- parent
    expected <- "directory"
  }
}

judgment_create_posix_install_root <- function(root) {
  unusable <- function(path) {
    stop(paste0("JudgmentLLM cannot safely use the installation path ", shQuote(path), ". ",
                "Set R_USER_DATA_DIR to a fresh location directly under your home directory ",
                "and run install_backend() again."), call. = FALSE)
  }
  ancestor <- root
  while (is.na(judgment_path_info(ancestor)$type) &&
         !identical(ancestor, dirname(ancestor))) {
    ancestor <- dirname(ancestor)
  }
  if (!identical(ancestor, root)) {
    bad <- judgment_untrusted_posix_path(ancestor, require_private = FALSE)
    if (!is.null(bad)) unusable(bad)
    previous_umask <- Sys.umask("0077")
    on.exit(Sys.umask(previous_umask), add = TRUE)
    dir.create(root, recursive = TRUE, mode = "0700", showWarnings = FALSE)
  }
  bad <- judgment_untrusted_posix_path(root)
  if (!is.null(bad)) unusable(bad)
}

judgment_trusted_legacy <- function(console, resolved = NULL) {
  if (.Platform$OS.type == "windows") {
    return(judgment_windows_access(console, final_file = TRUE, strict = FALSE, chain = TRUE))
  }
  path <- path.expand(judgment_posix_path(console))
  if (!judgment_private_path(dirname(path), require_private = FALSE)) return(FALSE)
  target <- tryCatch(normalizePath(path, winslash = "/", mustWork = TRUE),
                     error = function(e) NULL, warning = function(w) NULL)
  !is.null(target) && (is.null(resolved) || identical(target, resolved)) &&
    judgment_private_path(target, final_file = TRUE, require_private = FALSE)
}

judgment_console <- function(generation) {
  if (.Platform$OS.type == "windows") file.path(generation, "env", "Scripts", "judgmentllm.exe")
  else file.path(generation, "env", "bin", "judgmentllm")
}

# Resolve a link component by component within the inspected inventory. A
# target that leaves the generation and later comes back still fails.
judgment_posix_link_target <- function(target, generation, paths, types, links,
                                       parent = character(), followed = character()) {
  prefix <- paste0(generation, "/")
  if (startsWith(target, "/")) {
    if (!startsWith(target, prefix)) return(NULL)
    target <- substring(target, nchar(prefix) + 1L)
    parent <- character()
  }
  for (part in strsplit(target, "/", fixed = TRUE)[[1L]]) {
    if (length(parent)) {
      current <- match(paste(parent, collapse = "/"), paths)
      if (is.na(current) || types[[current]] != "directory") return(NULL)
    }
    if (part %in% c("", ".")) next
    if (part == "..") {
      if (!length(parent)) return(NULL)
      parent <- parent[-length(parent)]
      next
    }
    path <- paste(c(parent, part), collapse = "/")
    index <- match(path, paths)
    if (is.na(index)) return(NULL)
    if (types[[index]] == "symlink") {
      if (path %in% followed) return(NULL)
      parent <- judgment_posix_link_target(links[[path]], generation, paths, types, links,
                                           parent, c(followed, path))
      if (is.null(parent)) return(NULL)
    } else parent <- c(parent, part)
  }
  parent
}

judgment_posix_launch_cache <- new.env(parent = emptyenv())

judgment_launch_digest <- function(generation) {
  cache <- judgment_posix_launch_cache
  entries <- cache$entries
  entry <- entries[[generation]] %||% new.env(parent = emptyenv())
  entries[[generation]] <- NULL
  entries <- c(setNames(list(entry), generation), entries)
  cache$entries <- head(entries, 8L)
  entry
}

# Nested public operations share one verification scope. Retain per-generation
# fingerprints only until the owning call exits, including errors and interrupts.
judgment_backend_operation <- new.env(parent = emptyenv())

judgment_begin_backend_operation <- function() {
  if (!is.null(judgment_backend_operation$launches)) return(FALSE)
  judgment_backend_operation$launches <- new.env(parent = emptyenv())
  TRUE
}

judgment_end_backend_operation <- function(owner) {
  if (owner) judgment_backend_operation$launches <- NULL
}

judgment_launch_cache <- function(generation) {
  launches <- judgment_backend_operation$launches
  if (is.null(launches)) return(NULL)
  if (!exists(generation, envir = launches, inherits = FALSE)) {
    assign(generation, new.env(parent = emptyenv()), envir = launches)
  }
  get(generation, envir = launches, inherits = FALSE)
}

judgment_has_inspection_protocol <- function(identity) {
  release <- judgment_release()
  identical(release$inspection_identity_version, 1L) &&
    identical(identity$package_payload_sha256, release$payload_sha256)
}

# Project the versioned offline snapshot into the existing single-query
# envelopes so every caller still applies its own role and runtime checks.
judgment_backend_information <- function(executable, args, timeout, output_limit, run) {
  if (is.null(judgment_backend_operation$launches) || .Platform$OS.type != "unix") return(NULL)
  release <- judgment_release()
  if (!identical(release$inspection_identity_version, 1L)) return(NULL)
  root <- judgment_install_root()
  if (!dir.exists(root)) return(NULL)
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  generation <- dirname(dirname(dirname(executable)))
  if (!identical(dirname(generation), root) ||
      !identical(executable, judgment_console(generation))) return(NULL)
  evidence <- judgment_completion(generation, root)
  if (!judgment_current_kit(evidence, release, release$platforms[[judgment_platform()$target]])) return(NULL)
  if (!judgment_private_path(root) || !judgment_verified_launch(generation, root, evidence, allow_scoped = TRUE)) {
    stop("The selected JudgmentLLM installation failed verification.", call. = FALSE)
  }
  cache <- judgment_launch_cache(generation)
  snapshot <- cache$information
  if (is.null(snapshot)) {
    # The snapshot includes the existing managed verification. Keep its
    # usual allowance within the caller's overall execution deadline.
    reply <- run(c("inspection-identity", "--json"), max(timeout, 30), 16384L)
    envelope <- tryCatch(jsonlite::parse_json(reply$stdout), error = function(e) NULL,
                         warning = function(w) NULL)
    data <- envelope$data
    if (!identical(reply$status, 0L) || !identical(envelope$schema_version, 1L) ||
        !identical(envelope$command, "inspection-identity") ||
        !identical(envelope$status, "ok") || !is.null(envelope$error) ||
        !is.null(envelope$run_id) || !is.null(envelope$run_status) || length(envelope$artifacts) ||
        !identical(data$inspection_identity_version, 1L) ||
        !identical(data$installed$package_version, release$backend_version) ||
        !identical(data$managed$package_version, release$backend_version) ||
        !identical(data$installed$package_payload_sha256, release$payload_sha256) ||
        !identical(data$managed$package_payload_sha256, release$payload_sha256) ||
        !identical(data$execution$capability_contract_version, 1L) ||
        !is.list(data$protocols) ||
        !all(vapply(data$protocols, function(x) is.character(x) && length(x) == 1L &&
                    !is.na(x) && nzchar(x), logical(1L)))) {
      stop("Could not verify the reviewed JudgmentLLM inspection identity.", call. = FALSE)
    }
    snapshot <- cache$information <- envelope
  }
  data <- snapshot$data
  stdout <- if (identical(args, "--version")) {
    paste0("judgmentllm ", data$installed$package_version, "\n")
  } else if (identical(args, "--capabilities")) {
    jsonlite::toJSON(data$protocols, auto_unbox = TRUE, null = "null")
  } else {
    snapshot$command <- args[[1L]]
    snapshot$artifacts <- as.list(setNames(character(), character()))
    snapshot$data <- if (identical(args[[1L]], "capabilities")) data$execution else
      if ("--managed" %in% args) data$managed else data$installed
    jsonlite::toJSON(snapshot, auto_unbox = TRUE, null = "null")
  }
  if (nchar(stdout, type = "bytes") > output_limit) {
    stop("The reviewed JudgmentLLM inspection identity exceeds the response limit.", call. = FALSE)
  }
  list(status = 0L, stdout = as.character(stdout), stderr = "")
}

judgment_posix_launch_tree <- function(roots) {
  # Enumerate one level at a time. Repeated recursive fs scans can terminate R
  # during discovery. Keep using lstat metadata and never descend into links.
  levels <- list(fs::file_info(roots, follow = FALSE))
  directories <- roots
  while (length(directories)) {
    children <- unlist(lapply(directories, function(directory) {
      directory <- judgment_posix_path(directory)
      if (file.access(directory, mode = 5L) != 0L) {
        stop("An installed backend directory is unavailable.", call. = FALSE)
      }
      list.files(directory, all.files = TRUE, full.names = TRUE, no.. = TRUE)
    }), use.names = FALSE)
    if (!length(children)) break
    info <- fs::file_info(judgment_posix_path(children, for_fs = TRUE), follow = FALSE)
    if (anyNA(info$type)) stop("An installed backend entry is unavailable.", call. = FALSE)
    levels[[length(levels) + 1L]] <- info
    directories <- as.character(info$path[info$type == "directory"])
  }
  do.call(rbind, levels)
}

judgment_posix_launch_hash <- function(console, generation) {
  generation <- as.character(fs::path_abs(generation))
  roots <- file.path(generation, c("env", "python"))
  config <- file.path(generation, "env", "pyvenv.cfg")
  if (!all(vapply(roots, judgment_private_path, logical(1L), private = generation)) ||
      !judgment_private_path(config, generation, final_file = TRUE) ||
      !judgment_private_path(console, generation, final_file = TRUE)) return(NULL)

  cache <- judgment_launch_digest(generation)
  if (!is.null(cache$tree_paths)) {
    # Directory inode and change time are part of the fingerprint. A changed
    # directory forces rediscovery, including entries absent from this list.
    paths <- judgment_posix_path(cache$tree_paths, for_fs = TRUE)
    tree <- fs::file_info(paths, fail = FALSE, follow = FALSE)
    if (identical(cache$stat, judgment_launch_stat(tree)) &&
        identical(cache$links, Sys.readlink(cache$tree_paths[cache$link]))) {
      return(cache$hash)
    }
  }
  scope <- judgment_launch_cache(generation)
  if (!is.null(scope)) scope$information <- NULL
  tree <- judgment_posix_launch_tree(roots)
  paths <- substring(as.character(tree$path), nchar(generation) + 2L)
  tree <- tree[order(paths, method = "radix"), ]
  paths <- sort(paths, method = "radix")
  types <- as.character(tree$type)
  if (anyNA(tree$permissions) || anyNA(tree$user) || anyNA(types) ||
      !all(types %in% c("directory", "file", "symlink")) ||
      !all(tree$user == unname(Sys.info()[["effective_user"]])) ||
      any(bitwAnd(as.integer(tree$permissions[types != "symlink"]), 18L) != 0L)) return(NULL)

  link <- types == "symlink"
  links <- stats::setNames(Sys.readlink(as.character(tree$path[link])), paths[link])
  if (anyNA(links) || any(!nzchar(links))) return(NULL)
  resolve <- function(target) {
    parts <- judgment_posix_link_target(target, generation, paths, types, links)
    if (is.null(parts)) return(NULL)
    paste(parts, collapse = "/")
  }
  if (!all(vapply(names(links), function(path) !is.null(resolve(path)), logical(1L)))) return(NULL)

  read_setting <- function(key, lines) {
    matches <- grep(paste0("^", key, "[[:space:]]*="), lines, value = TRUE)
    if (length(matches) == 1L) trimws(sub("^[^=]*=", "", matches))
  }
  if (file.info(config)$size > 8192L) return(NULL)
  config_lines <- trimws(readLines(config, warn = FALSE))
  home <- read_setting("home", config_lines)
  if (is.null(home) || !startsWith(home, paste0(generation, "/"))) return(NULL)
  resolved_home <- resolve(home)
  interpreter <- resolve("env/bin/python")
  if (is.null(resolved_home) || !startsWith(resolved_home, "python/") ||
      !identical(types[match(resolved_home, paths)], "directory") ||
      is.null(interpreter) || !startsWith(interpreter, "python/") ||
      !identical(types[match(interpreter, paths)], "file") ||
      !identical(read_setting("include-system-site-packages", config_lines), "false")) return(NULL)

  hashes <- rep("", length(paths))
  hashes[link] <- unname(links)
  hashes[types == "file"] <- vapply(as.character(tree$path[types == "file"]), judgment_hash, "")
  hash <- digest::digest(list(paths, types, hashes), algo = "sha256")
  cache$tree_paths <- as.character(tree$path)
  cache$stat <- judgment_launch_stat(tree)
  cache$link <- link
  cache$links <- unname(links)
  cache$hash <- hash
  hash
}

judgment_launch_stat <- function(tree) {
  stat <- as.list(tree[c("type", "permissions", "user", "group", "size", "device_id", "inode")])
  # fs derives identical epoch times with different zone attributes for a
  # combined lstat and a directory walk. Compare their exact numeric values.
  stat$change_time <- as.numeric(tree$change_time)
  stat$modification_time <- as.numeric(tree$modification_time)
  stat
}

judgment_native_output_default <- function(provider, endpoint, mode) {
  if (is.null(mode)) return(NULL)
  judgment_release()$native_output_defaults[[paste(provider, endpoint, sep = "/")]][[mode]]
}

judgment_backend_candidates <- function(legacy) {
  defer <- .Platform$OS.type == "unix" &&
    identical(judgment_release()$inspection_identity_version, 1L)
  installations <- judgment_installations(verify = !defer)
  registered <- c(installations$current, installations$historical)
  structure(unique(c(registered, legacy)), registered = registered, verify_registered = defer)
}

judgment_path_below <- function(path, roots, windows) {
  if (windows) {
    path <- tolower(chartr("\\", "/", path))
    roots <- tolower(chartr("\\", "/", roots))
  }
  roots <- sub("/+$", "", roots, useBytes = !windows)
  path <- sub("/+$", "", path, useBytes = !windows)
  any(path == roots | startsWith(path, paste0(roots, "/")))
}

# Automatic legacy selection must stay outside managed storage for the entire
# path walk. A managed path can only enter discovery through registration.
judgment_external_console_path <- function(path, root = judgment_install_root()) {
  windows <- .Platform$OS.type == "windows"
  if (!windows) root <- judgment_posix_path(root, for_fs = TRUE)
  root <- as.character(fs::path_abs(root))
  if (!windows) root <- judgment_posix_path(root)
  root_info <- judgment_path_info(root, follow = TRUE)
  managed_directory <- isTRUE(root_info$type == "directory")
  has_identity <- managed_directory && isTRUE(root_info$inode > 0) && !is.na(root_info$device_id)
  if (managed_directory && !has_identity) return(NULL)
  roots <- c(root, if (managed_directory) normalizePath(root, winslash = "/", mustWork = TRUE))

  in_managed_storage <- function(path) judgment_path_below(path, roots, windows)
  same_managed_directory <- function(info) {
    has_identity && isTRUE(info$type == "directory") &&
      isTRUE(info$device_id == root_info$device_id && info$inode == root_info$inode)
  }

  if (!windows) path <- judgment_posix_path(path)
  path <- path.expand(path)
  if (windows) {
    path <- judgment_windows_location(path)
    if (is.null(path)) return(NULL)
    path <- chartr("\\", "/", path)
  }

  walk <- function(spelling, current, followed = character()) {
    if (windows) {
      current <- substr(spelling, 1L, 3L)
      spelling <- substring(spelling, 4L)
    } else if (startsWith(spelling, "/")) {
      current <- "/"
      spelling <- sub("^/+", "", spelling, useBytes = TRUE)
    }
    absolute <- file.path(current, spelling)
    if (!windows) absolute <- judgment_posix_path(absolute, for_fs = TRUE)
    normalized <- as.character(fs::path_norm(absolute))
    if (!windows) normalized <- judgment_posix_path(normalized)
    if (in_managed_storage(current) || in_managed_storage(normalized) ||
        same_managed_directory(judgment_path_info(current))) return(NULL)

    kind <- "directory"
    for (component in strsplit(spelling, "/", fixed = TRUE, useBytes = !windows)[[1L]]) {
      if (kind != "directory") return(NULL)
      if (component %in% c("", ".")) next
      if (component == "..") {
        current <- dirname(current)
        next
      }
      next_path <- file.path(current, component)
      if (in_managed_storage(next_path)) return(NULL)
      info <- judgment_path_info(next_path)
      kind <- as.character(info$type)
      if (is.na(kind) || same_managed_directory(info)) return(NULL)
      if (kind == "symlink") {
        # Windows legacy discovery independently refuses every reparse point.
        if (windows || next_path %in% followed) return(NULL)
        target <- Sys.readlink(next_path)
        if (is.na(target) || !nzchar(target)) return(NULL)
        resolved <- walk(judgment_posix_path(target), current, c(followed, next_path))
        if (is.null(resolved)) return(NULL)
        current <- resolved$path
        kind <- resolved$kind
      } else current <- next_path
    }
    list(path = current, kind = kind)
  }

  selected <- walk(path, getwd())
  if (is.null(selected) || selected$kind != "file") return(NULL)
  canonical <- normalizePath(selected$path, winslash = "/", mustWork = TRUE)
  if (!in_managed_storage(canonical)) canonical
}

judgment_automatic_console <- function(path, candidates) {
  if (path %in% attr(candidates, "registered", exact = TRUE)) {
    resolved <- resolve_backend_file(path)
    if (is.null(resolved) || !isTRUE(attr(candidates, "verify_registered", exact = TRUE))) {
      return(resolved)
    }
    return(tryCatch(judgment_check_selected(path, resolved), error = function(e) NULL,
                    warning = function(w) NULL))
  }
  external <- tryCatch(judgment_external_console_path(path),
                       error = function(e) NULL, warning = function(w) NULL)
  if (is.null(external) || !judgment_trusted_legacy(path, external)) return(NULL)
  resolved <- resolve_backend_file(external)
  if (identical(resolved, external)) resolved
}

judgment_windows_launch_hash <- function(generation) {
  files <- sort(list.files(file.path(generation, c("env", "python")), all.files = TRUE,
                           recursive = TRUE, full.names = TRUE), method = "radix")
  if (!length(files)) return(NULL)
  hashes <- vapply(files, judgment_hash, "")
  relative <- substring(files, nchar(generation) + 2L)
  digest::digest(paste(relative, hashes, sep = "/", collapse = "\n"), algo = "sha256",
                 serialize = FALSE)
}

judgment_managed_launch_hash <- function(console, generation) {
  tryCatch({
    if (.Platform$OS.type != "windows") return(judgment_posix_launch_hash(console, generation))
    if (judgment_windows_access(console, generation, final_file = TRUE, chain = TRUE)) {
      judgment_windows_launch_hash(generation)
    }
  }, error = function(e) NULL, warning = function(w) NULL)
}

# Installation metadata identifies the launcher kit separately from the
# Python payload. A launcher-only update leaves the payload unchanged.
judgment_completion <- function(generation, root) {
  record <- file.path(generation, "complete.json")
  if (!file.exists(record) || !judgment_private_path(record, root, final_file = TRUE) ||
      file.info(record)$size > 8192L) return(NULL)
  evidence <- tryCatch(jsonlite::read_json(record), error = function(e) NULL)
  if (is.list(evidence)) evidence
}

judgment_verified_launch <- function(generation, root, evidence, allow_scoped = FALSE) {
  console <- judgment_console(generation)
  if (!file.exists(console) || !judgment_private_path(console, root, final_file = TRUE)) return(FALSE)
  if (!(identical(evidence$schema_version, 1L) || identical(evidence$schema_version, 2L)) ||
      !identical(evidence$generation, basename(generation)) ||
      !identical(evidence$console_sha256, judgment_hash(console))) return(FALSE)
  scope <- if (.Platform$OS.type == "unix") judgment_launch_cache(generation)
  release <- if (!is.null(scope) && allow_scoped) judgment_release()
  scoped <- identical(release$inspection_identity_version, 1L) &&
    judgment_current_kit(evidence, release, release$platforms[[judgment_platform()$target]])
  if (scoped && identical(scope$selection$evidence, evidence) &&
      identical(scope$selection$root, root)) return(TRUE)
  if (identical(evidence$schema_version, 2L)) {
    observed <- judgment_managed_launch_hash(console, generation)
    if (is.null(observed) || !identical(observed, evidence$launch_sha256)) return(FALSE)
  } else if (.Platform$OS.type != "windows" ||
             !judgment_windows_access(console, generation, final_file = TRUE, chain = TRUE)) return(FALSE)
  if (scoped) scope$selection <- list(root = root, evidence = evidence)
  TRUE
}

# A positive scope entry may serve nested read-only discovery. Before every
# real subprocess, recheck the fingerprint and completion record so a change
# between a progress callback, identity lookup and dispatch cannot be hidden.
judgment_verify_process_launch <- function(requested, resolved) {
  launches <- judgment_backend_operation$launches
  if (is.null(launches) || .Platform$OS.type != "unix") return(TRUE)
  generation <- dirname(dirname(dirname(requested)))
  entry <- get0(generation, envir = launches, inherits = FALSE)$selection
  if (is.null(entry) || !identical(requested, judgment_console(generation))) return(TRUE)
  evidence <- judgment_completion(generation, entry$root)
  identical(requested, resolved) && identical(evidence, entry$evidence) &&
    judgment_private_path(entry$root) && judgment_verified_launch(generation, entry$root, evidence)
}

# A directly selected older console can read its original. Selection by
# path must not bypass verification inside the shared installation directory.
judgment_check_selected <- function(supplied, console) {
  root <- judgment_install_root()
  if (!dir.exists(root)) return(console)
  windows <- .Platform$OS.type == "windows"
  canonical <- normalizePath(root, winslash = "/", mustWork = TRUE)
  same <- function(a, b) if (windows) identical(tolower(a), tolower(b)) else identical(a, b)
  spelling <- path.expand(supplied)
  if (!windows) spelling <- judgment_posix_path(spelling, for_fs = TRUE)
  spelling <- as.character(fs::path_abs(spelling))
  if (!windows) spelling <- judgment_posix_path(spelling)
  if (judgment_path_below(spelling, c(root, canonical), windows) && !same(spelling, console)) {
    stop("The selected managed command was redirected.", call. = FALSE)
  }
  if (!judgment_path_below(console, canonical, windows)) {
    # Check the original spelling too. Normalizing a redirected command first
    # would discard the fact that the caller selected a managed installation.
    if (windows) supplied <- spelling
    external <- judgment_external_console_path(supplied, root)
    if (!is.null(external) && same(external, console)) return(console)
  } else {
    generation <- dirname(dirname(dirname(console)))
    if (same(dirname(generation), canonical) && same(console, judgment_console(generation)) &&
        judgment_private_path(root)) {
      evidence <- judgment_completion(generation, canonical)
      if (!is.null(evidence) && judgment_verified_launch(generation, canonical, evidence, allow_scoped = TRUE)) return(console)
    }
  }
  stop("The selected JudgmentLLM installation failed verification.", call. = FALSE)
}

judgment_current_kit <- function(evidence, release, kit) {
  identical(evidence$schema_version, 2L) &&
    identical(evidence$payload_sha256, release$payload_sha256) &&
    is.character(kit$sha256) && identical(evidence$asset_sha256, kit$sha256)
}

# Call only after discovery has verified the selected launch chain. The
# package payload identifies the scientific reader, not its installer.
judgment_selected_kit <- function(console) {
  root <- judgment_install_root()
  if (is.null(console) || !dir.exists(root)) return("external")
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  if (!judgment_path_below(console, root, .Platform$OS.type == "windows")) return("external")
  evidence <- judgment_completion(dirname(dirname(dirname(console))), root)
  if (is.null(evidence)) return("unverified")
  release <- judgment_release()
  if (!identical(evidence$payload_sha256, release$payload_sha256)) return("historical")
  kit <- release$platforms[[judgment_platform()$target]]
  if (judgment_current_kit(evidence, release, kit)) "current" else "superseded"
}

judgment_launcher_update <- function() {
  paste("The selected JudgmentLLM launcher needs an update for new managed runs.",
        "Run install_backend() and clear the old selection. Keep your saved runs.")
}

judgment_installations <- function(root = judgment_install_root(), verify = TRUE) {
  current <- historical <- character()
  issue <- NULL
  if (dir.exists(root) && judgment_private_path(root)) {
    release <- judgment_release()
    kit <- release$platforms[[judgment_platform()$target]]
    for (generation in list.dirs(root, full.names = TRUE, recursive = FALSE)) {
      evidence <- judgment_completion(generation, root)
      if (is.null(evidence)) next
      same <- identical(evidence$payload_sha256, release$payload_sha256)
      if (verify && !judgment_verified_launch(generation, root, evidence)) {
        if (same) issue <- "The installed JudgmentLLM files failed verification."
      } else if (judgment_current_kit(evidence, release, kit)) {
        current <- c(current, judgment_console(generation))
      } else if (same) {
        if (is.null(issue)) issue <- "The installed JudgmentLLM launcher needs an update."
      } else {
        # Earlier scientific producers can still read their own originals.
        historical <- c(historical, judgment_console(generation))
      }
    }
  }
  list(current = current, historical = historical, issue = if (!length(current)) issue)
}

judgment_registered_consoles <- function(root = judgment_install_root()) {
  verified <- judgment_installations(root)
  c(verified$current, verified$historical)
}

judgment_install_problem <- function() {
  issue <- judgment_installations()$issue
  if (!is.null(issue)) paste(issue, "Run install_backend() from either R package.",
                            "Keep your existing installation and saved runs.")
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
#' @param bundle Optional path to the exact local backend archive listed for
#'   this platform in the installed R package's release manifest. Omit it to
#'   download the matching published asset.
#' @param release_url Optional versioned HTTPS origin for the same pinned assets.
#' @return Invisibly, installation status, version, and verified runtime identity.
#' @seealso [check_setup()] to check this installation in a fresh R session.
#' @family installed backend
#' @export
install_backend <- function(bundle = NULL, release_url = NULL) {
  platform <- judgment_platform()
  if (!platform$recognized) stop("Use native R on a supported JudgmentLLM platform.", call. = FALSE)
  release <- judgment_release()
  kit <- release$platforms[[platform$target]]
  if (is.null(kit)) stop("This R build has no pinned backend asset for your platform.", call. = FALSE)
  if (!is.null(bundle) && !is.null(release_url)) stop("Supply a bundle or an HTTPS origin.", call. = FALSE)
  root <- judgment_install_root()
  windows <- .Platform$OS.type == "windows"
  if (windows) {
    if (!judgment_windows_access(root, operation = "root")) {
      stop("Could not securely create the private JudgmentLLM installation folder.", call. = FALSE)
    }
    if (!judgment_private_path(root)) stop("The per-user JudgmentLLM folder must be private.", call. = FALSE)
  } else judgment_create_posix_install_root(root)
  lock_path <- file.path(root, ".install.lock")
  safe_lock <- if (windows) judgment_windows_access(lock_path, root, final_file = TRUE, operation = "lock")
    else if (file.exists(lock_path) || fs::is_link(lock_path)) judgment_private_path(lock_path, root, final_file = TRUE)
    else TRUE
  if (!safe_lock) stop("The installation lock is not a trusted regular file.", call. = FALSE)
  lock <- filelock::lock(lock_path, timeout = 600000)
  if (is.null(lock)) stop("Another backend installation is still running. Try again later.", call. = FALSE)
  on.exit(filelock::unlock(lock), add = TRUE)
  for (console in judgment_installations(root)$current) {
    identity <- tryCatch(judgment_installed_identity(console, release, kit), error = function(e) NULL)
    if (!is.null(identity)) {
      message("Compatible JudgmentLLM installation already available.")
      return(invisible(list(status = "reused", version = release$backend_version, identity = identity)))
    }
  }
  if (!windows) {
    # Keep generation files private, including files created by the bootstrap child.
    previous_umask <- Sys.umask("0077")
    on.exit(Sys.umask(previous_umask), add = TRUE, after = FALSE)
  }
  # Completion metadata carries the payload identity. Leave room for long
  # dependency filenames under the Windows per-user installation path.
  prefix <- if (windows) "j-" else paste0("backend-", substr(release$payload_sha256, 1L, 12L), "-")
  generation <- tempfile(prefix, tmpdir = root)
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
  if (windows && !judgment_windows_access(generation, operation = "tree")) {
    stop("The verified backend archive did not extract to a trusted Windows directory.", call. = FALSE)
  }
  if (!windows) {
    Sys.chmod(list.files(generation, recursive = TRUE, full.names = TRUE, all.files = TRUE), "0600")
    Sys.chmod(fs::dir_ls(generation, recurse = TRUE, all = TRUE, type = "directory"), "0700")
    Sys.chmod(interpreter, "0700")
  }
  installer <- switch(platform$target,
                      "windows-x86_64" = "install_windows.py", "linux-x86_64" = "install_linux.py",
                      "install_macos.py")
  message("Installing the verified backend locally.")
  result <- processx::run(interpreter, c("-I", file.path(generation, installer),
    file.path(generation, "wheels", "manifest.json"), file.path(generation, "env")),
    env = judgment_bootstrap_env(), error_on_status = FALSE, timeout = 600)
  if (result$status != 0L) {
    if (windows && grepl("Windows Long Path support|WinError 206|filename or extension is too long",
                         result$stderr, ignore.case = TRUE)) {
      stop("Windows could not unpack a dependency at this path. Use a shorter private local ",
           "R user-data directory with R_USER_DATA_DIR and retry install_backend(). ",
           "Keep existing installations and saved studies at their original locations.", call. = FALSE)
    }
    stop("Backend installation failed. ", trimws(result$stderr), call. = FALSE)
  }
  console <- judgment_console(generation)
  if (.Platform$OS.type != "windows") {
    Sys.chmod(fs::dir_ls(file.path(generation, "env"), recurse = TRUE, type = "directory"), "0700")
    Sys.chmod(file.path(generation, "env", "pyvenv.cfg"), "0600")
    Sys.chmod(console, "0700")
  }
  launch_sha256 <- judgment_managed_launch_hash(console, generation)
  if (is.null(launch_sha256)) {
    stop("The installed backend launch chain could not be verified.", call. = FALSE)
  }
  identity <- judgment_installed_identity(console, release, kit)
  if (is.null(identity)) stop("Installed runtime or backend identity failed verification.", call. = FALSE)
  unlink(c(archive, file.path(generation, "wheels")), recursive = TRUE)
  temporary <- file.path(generation, "complete.tmp")
  evidence <- list(schema_version = 2L, generation = basename(generation),
    console_sha256 = judgment_hash(console), launch_sha256 = launch_sha256,
    payload_sha256 = release$payload_sha256, asset_sha256 = kit$sha256, identity = identity)
  jsonlite::write_json(evidence, temporary, auto_unbox = TRUE)
  if (.Platform$OS.type != "windows") Sys.chmod(temporary, "0600")
  if (!file.rename(temporary, file.path(generation, "complete.json"))) {
    stop("Could not activate the verified backend. Run install_backend() again.", call. = FALSE)
  }
  message("JudgmentLLM installed for both R packages. Run check_setup() next.")
  invisible(list(status = "installed", version = release$backend_version, identity = identity))
}
