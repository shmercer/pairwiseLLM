if (WINDOWS) {
  dest <- file.path(R_PACKAGE_DIR, "exec")
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  if (!file.copy("windows-retained-file.exe", dest, overwrite = TRUE)) {
    stop("Could not install the Windows retained-file check")
  }
  if (unlink("windows-retained-file.exe") != 0L) {
    stop("Could not clean the generated Windows retained-file check")
  }
} else {
  dest <- file.path(R_PACKAGE_DIR, paste0("exec", R_ARCH))
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  helper <- file.path(dest, "pairwisellm-exec")
  if (!file.copy("pairwisellm-exec", helper, overwrite = TRUE) ||
      !Sys.chmod(helper, "0755")) stop("Could not install the POSIX launch helper")
  writeLines(c(R.version$platform, unname(tools::md5sum(helper))),
             paste0(helper, ".identity"))
}
