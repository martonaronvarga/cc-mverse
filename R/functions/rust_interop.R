# Binary lookup for the historical cache checker. New runs use runtime.R.
find_rust_binary <- function(paths) {
  candidates <- c(
    Sys.getenv("PROCESS_BIN"),
    file.path(paths$rust_target, "process"),
    file.path(paths$root, "rust", "target", "release", "process"),
    Sys.which("process")
  )
  for (p in candidates) {
    if (nzchar(p) && file.exists(p)) {
      return(normalizePath(p))
    }
  }
  stop("Rust binary 'process' not found. Run: cargo build --release")
}
