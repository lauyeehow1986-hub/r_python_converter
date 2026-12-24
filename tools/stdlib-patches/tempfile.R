# Temporary files belong in R's own folder for the session, which R deletes.
function(source) {
  start <- "def _candidate_tempdir_list():"
  stopifnot(grepl(start, source, fixed = TRUE))
  source <- sub("    dirlist = []\n", "    dirlist = [_os._session_tempdir()]\n", source, fixed = TRUE)
  stopifnot(grepl("_session_tempdir", source, fixed = TRUE))
  source
}
