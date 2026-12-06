if (!WINDOWS) {
  dest <- file.path(R_PACKAGE_DIR, paste0("exec", R_ARCH))
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  helper <- file.path(dest, "pairwisellm-exec")
  if (!file.copy("pairwisellm-exec", helper, overwrite = TRUE) ||
      !Sys.chmod(helper, "0755")) stop("Could not install the POSIX launch helper")
  writeLines(c(R.version$platform, unname(tools::md5sum(helper))),
             paste0(helper, ".identity"))
}
