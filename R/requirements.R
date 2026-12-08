# =============================================================================
# requirements.R - clear messages when a needed package is missing
# =============================================================================
# Created: 2026-12-08
# Author:  Lukas Bierhoff
#
# The samplers (nimble, rstan, rjags / jagsUI / R2jags) are optional: each
# user needs only the one they use, so they are listed under "Suggests" in
# DESCRIPTION and are not installed with this package. The functions that
# need a sampler check for it first and stop with a message that says what
# is missing and how to install it, instead of a cryptic error later in a
# worker. Nothing is ever installed automatically.
#
# What is inside:
#   compiler_note, jags_note   extra advice for software R cannot install
#   engine_package()           which R package an engine needs
#   need_package()             stop with a clear message if a package is missing
# =============================================================================

# Extra advice printed with the message. nimble and Stan compile every
# model with C++; JAGS is a program of its own that rjags uses.
compiler_note <- paste0(
  "It also needs a C++ compiler to compile models: on Windows Rtools ",
  "(https://cran.r-project.org/bin/windows/Rtools/), on a Mac the Xcode ",
  "command line tools (xcode-select --install), on Linux the build tools ",
  "(e.g. build-essential).")
jags_note <- paste0(
  "rjags (used by jagsUI and R2jags too) also needs the JAGS program ",
  "(version 4), installed separately: https://mcmc-jags.sourceforge.io")

# The R package a sampler engine needs, and the advice that goes with it.
# engine: "nimble", "stan", "jags", or an engine added with
# register_reader(). Returns list(pkg, note), or NULL when there is nothing
# to check (an engine added by the user).
engine_package <- function(engine) {
  switch(engine,
         nimble = list(pkg = "nimble", note = compiler_note),
         stan   = list(pkg = "rstan", note = compiler_note),
         jags   = list(pkg = "rjags", note = jags_note),
         NULL)
}

# Stop with a clear message when package `pkg` is not installed or cannot
# be loaded (rjags cannot be loaded without the JAGS program, for example).
# pkg: the package name; who: what needs it, e.g. "nimbleMCMC_parallel()";
# note: optional extra advice (one line). Returns TRUE (invisibly) when the
# package is there.
need_package <- function(pkg, who, note = NULL) {
  if (requireNamespace(pkg, quietly = TRUE)) return(invisible(TRUE))
  stop(who, " needs the R package '", pkg, "', which is not installed (or cannot be loaded).\n",
       "  Install it with: install.packages(\"", pkg, "\")",
       if (!is.null(note)) paste0("\n  ", note),
       call. = FALSE)
}
