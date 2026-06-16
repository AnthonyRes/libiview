# ══════════════════════════════════════════════════════════════════════════════
# tools/install_git_hooks.R
# Run once after cloning (or any time the hook needs reinstalling):
#
#   source("tools/install_git_hooks.R")
#   # or from the terminal:
#   Rscript tools/install_git_hooks.R
#
# What it does:
#   Copies tools/pre-commit → .git/hooks/pre-commit and makes it executable.
#   The hook runs the full testthat suite before every `git commit`.
#   If any test fails, the commit is aborted.
# ══════════════════════════════════════════════════════════════════════════════

root     <- if (nzchar(Sys.getenv("GIT_DIR"))) "." else getwd()
src      <- file.path(root, "tools", "pre-commit")
dest_dir <- file.path(root, ".git", "hooks")
dest     <- file.path(dest_dir, "pre-commit")

if (!file.exists(src))      stop("Source hook not found: ", src)
if (!dir.exists(dest_dir))  stop(".git/hooks/ not found — is this a git repository?")

file.copy(src, dest, overwrite = TRUE)
Sys.chmod(dest, mode = "0755")

message("✅  pre-commit hook installed at ", dest)
message("    Tests will run automatically before every commit.")
message("    To skip once (use sparingly): git commit --no-verify")
