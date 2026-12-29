windows_retained_path <- function(path) {
  if (.Platform$OS.type != "windows" || length(path) != 1L || is.na(path) ||
      nchar(path, type = "bytes") < 260L) return(path)
  path <- chartr("\\", "/", path)
  if (startsWith(path, "//?/")) return(chartr("/", "\\", path))
  if (startsWith(path, "//")) path <- paste0("UNC/", substring(path, 3L))
  else if (!grepl("^[A-Za-z]:/", path)) return(path)
  paste0("\\\\?\\", chartr("/", "\\", path))
}

windows_retained_regular <- function(path) {
  helper <- system.file("exec", "windows-retained-file.exe", package = "pairwiseLLM")
  if (!nzchar(helper)) return(FALSE)
  answer <- tryCatch(processx::run(helper, path, timeout = 5000L, error_on_status = FALSE),
                     error = function(e) NULL)
  identical(answer$status, 0L)
}

windows_retained_real_path <- function(path) {
  native <- windows_retained_path(path)
  result <- normalizePath(native, winslash = "/", mustWork = TRUE)
  if (identical(native, path)) return(result)
  result <- chartr("\\", "/", result)
  if (startsWith(result, "//?/UNC/")) return(paste0("//", substring(result, 9L)))
  if (startsWith(result, "//?/")) substring(result, 5L) else result
}
