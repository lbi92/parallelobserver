# =============================================================================
# test_nimble_parallel_parts.R - tests: the parts of nimbleMCMC_parallel()
# =============================================================================
# Created: 2026-12-08
# Author:  Lukas Bierhoff
#
# The parts of nimbleMCMC_parallel() that need no worker processes and no
# compiling: chains per worker, seeds, putting results together, finding
# what the workers need, and re-defining nimbleFunctions from their parts.
# (The full function against nimbleMCMC(): dev/test_nimble_parallel.R.)
#
# What is inside (each "##" block is one group of checks):
#   chain_inits(), chain_seeds(), choose_ncores()
#   combine_chain_results(), assemble_nimble_result()
#   code_names(), collect_worker_objects(), find_user_object(),
#   explain_worker_error(), export names that do not exist, stop_workers()
#   capturing nimbleFunctions and defining them again (needs nimble;
#   skipped when nimble is not installed)
#
# Run with dev/run_unit_tests.R (or source() after loading the package).
# Stops with an error at the first check that fails.
# =============================================================================
if (!exists("chain_inits")) library(parallelobserver)

## initial values and seed of each chain, number of workers
stopifnot(identical(chain_inits(list(list(a = 1), list(a = 2)), 2), list(a = 2)),
          identical(chain_inits(list(a = 1), 2), list(a = 1)),
          is.function(chain_inits(function() list(a = 1), 2)),
          is.null(chain_inits(NULL, 1)))
stopifnot(identical(chain_seeds(TRUE, 3), c(1, 2, 3)), identical(chain_seeds(c(7, 9), 2), c(7, 9)),
          is.null(chain_seeds(FALSE, 3)))
stopifnot(choose_ncores(2, 4) == 2L, choose_ncores(8, 3) == 3L, choose_ncores(NULL, 1) == 1L,
          choose_ncores(NULL, 100) >= 1L)

## the chains' results back in chain order, in runMCMC()'s form
# mk(): a small samples matrix (2 x 2, columns a and b) filled with v
# out: what the workers send back, one result per chain (in any order: the
# chains are handed out by speed); ch: those put together in chain order;
# r / one: the result in runMCMC()'s form
mk <- function(v) matrix(v, 2, 2, dimnames = list(NULL, c("a", "b")))
out <- list(list(chains = 3L, samples = list(mk(3)), samples2 = NULL, derived = NULL),
            list(chains = 1L, samples = list(mk(1)), samples2 = NULL, derived = NULL),
            list(chains = 2L, samples = list(mk(2)), samples2 = NULL, derived = NULL))
ch <- combine_chain_results(out, 3)
stopifnot(identical(names(ch$samples), c("chain1", "chain2", "chain3")),
          identical(ch$samples$chain2, mk(2)), is.null(ch$samples2), is.null(ch$derived))
r <- assemble_nimble_result(ch, 3, samples = TRUE, samplesAsCodaMCMC = FALSE, summary = FALSE,
                            waic = NULL, WAIC = FALSE)
stopifnot(is.list(r), identical(names(r), c("chain1", "chain2", "chain3")))   # samples only: no wrapper list
one <- assemble_nimble_result(combine_chain_results(list(list(chains = 1L, samples = list(mk(5)))), 1),
                              1, samples = TRUE, samplesAsCodaMCMC = FALSE, summary = FALSE,
                              waic = NULL, WAIC = FALSE)
stopifnot(identical(one, mk(5)))                                                # one chain: the matrix
if (requireNamespace("nimble", quietly = TRUE) && requireNamespace("coda", quietly = TRUE)) {
  r <- assemble_nimble_result(ch, 3, samples = TRUE, samplesAsCodaMCMC = TRUE, summary = TRUE,
                              waic = list(WAIC = 1), WAIC = TRUE)
  stopifnot(identical(names(r), c("samples", "summary", "WAIC")), coda::is.mcmc.list(r$samples),
            identical(names(r$summary), c("chain1", "chain2", "chain3", "all.chains")))
  r <- assemble_nimble_result(ch, 3, samples = FALSE, samplesAsCodaMCMC = FALSE, summary = TRUE,
                              waic = NULL, WAIC = FALSE)
  stopifnot(identical(names(r), c("chain1", "chain2", "chain3", "all.chains")))  # summary only
}

## names used in code and functions (symbols and strings)
# nm: the names found
nm <- code_names(quote({ x ~ dfoo(a, b); if (sw) y <- 1 }))
stopifnot(all(c("dfoo", "a", "b", "sw", "x", "y") %in% nm))
stopifnot("my_sampler" %in% code_names(function(conf) conf$addSampler("m", type = "my_sampler")))

## finding the objects the workers need
# e: a fake user environment; f: what collect_worker_objects() found
# (values, nimble_fns, unreadable)
e <- new.env(parent = globalenv())
e$sw <- TRUE; e$N <- 5; e$big <- 1:3; e$helper <- function() sw2; e$sw2 <- 2
f <- collect_worker_objects(quote({ if (sw) for (i in 1:N) y[i] ~ dnorm(0, 1) }),
                            list(function() helper()), env = e, skip = "N")
stopifnot(identical(sort(names(f$values)), c("helper", "sw", "sw2")),  # N is a constant, big unused
          !length(f$nimble_fns), !length(f$unreadable))
f <- collect_worker_objects(quote(x ~ dnorm(0, 1)), list(), env = e, export = "big")
stopifnot(identical(names(f$values), "big"))
# stops at the global environment: base / package objects are not sent
stopifnot(is.null(find_user_object("dnorm", e)), identical(find_user_object("sw", e), e))
stopifnot(grepl("Hint", explain_worker_error("density function for dHN is not available")),
          !grepl("Hint", explain_worker_error("something else")))

## a name in export that does not exist gives a warning (w: the warnings)
w <- character(0)
withCallingHandlers(collect_worker_objects(quote(y ~ dnorm(0, 1)), list(), env = new.env(),
                                           export = c("no_such_object_xyz", "dnorm")),
                    warning = function(x) { w <<- c(w, conditionMessage(x)); invokeRestart("muffleWarning") })
stopifnot(length(w) == 1, grepl("no_such_object_xyz", w), !grepl("dnorm", w))

## stopping the workers: only processes with the recorded program name
# tab: a fake process table (pid 11 is still the worker, pid 12 has been
# reused by another program); killed: the pids the fake kill() was given
tab <- data.frame(pid = c(11L, 12L), name = c("Rscript.exe", "chrome.exe"), stringsAsFactors = FALSE)
killed <- integer(0)
fake_kill <- function(p) killed <<- c(killed, p)
stopifnot(identical(stop_workers(c(11L, 12L, 13L), "Rscript.exe", tab, fake_kill), 11L),
          identical(killed, 11L))
# no recorded name: nothing is stopped
killed <- integer(0)
stopifnot(!length(stop_workers(c(11L, 12L), "", tab, fake_kill)),
          !length(stop_workers(c(11L, 12L), NA_character_, tab, fake_kill)),
          !length(stop_workers(c(11L, 12L), NULL, tab, fake_kill)), !length(killed))

## nimbleFunctions: captured from their parts and defined again
if (requireNamespace("nimble", quietly = TRUE)) {
  suppressPackageStartupMessages(library(nimble))
  # ne: an environment with some user nimbleFunctions: a function used in
  # another (helper_nf), a distribution (dfoo / rfoo), a sampler (samp) and
  # a virtual class with one implementation (base_v / impl)
  ne <- new.env(parent = globalenv())
  evalq({
    helper_nf <- nimbleFunction(run = function(s = double(0)) { returnType(double(0)); return(s) })
    dfoo <- nimbleFunction(run = function(x = double(0), m = double(0), log = integer(0, default = 0)) {
      returnType(double(0)); lp <- dnorm(x, m, helper_nf(1), log = TRUE)
      if (log) return(lp) else return(exp(lp)) })
    rfoo <- nimbleFunction(run = function(n = integer(0), m = double(0)) {
      returnType(double(0)); return(rnorm(1, m, 1)) })
    samp <- nimbleFunction(contains = sampler_BASE,
      setup = function(model, mvSaved, target, control) { calcNodes <- model$getDependencies(target) },
      run = function() { model$calculate(calcNodes) },
      methods = list(reset = function() {}))
    base_v <- nimbleFunctionVirtual(run = function(x = double(0)) returnType(double(0)))
    impl <- nimbleFunction(contains = base_v, setup = function() {},
      run = function(x = double(0)) { returnType(double(0)); return(x + 1) })
  }, ne)
  f <- collect_worker_objects(quote(y ~ dfoo(0)), list(function(conf) conf$addSampler("y", type = samp),
                                                        function() impl), env = ne)
  # dfoo, its partner rfoo, helper_nf used inside it, the sampler, impl and its base class
  stopifnot(setequal(names(f$nimble_fns), c("dfoo", "rfoo", "helper_nf", "samp", "impl", "base_v")),
            f$nimble_fns$impl$contains_user == "base_v", f$nimble_fns$samp$contains_nimble == "sampler_BASE",
            f$nimble_fns$base_v$kind == "virtual", f$nimble_fns$dfoo$kind == "run")
  # the captured run function has the argument types and return type back
  r <- f$nimble_fns$dfoo$run
  stopifnot(identical(names(formals(r)), c("x", "m", "log")), identical(body(r)[[2]], quote(returnType(double(0)))))
  # defining them again (here in this session: they replace the originals in
  # the global environment, as in a worker)
  rebuild_nimble_functions(f$nimble_fns)
  stopifnot(all(vapply(names(f$nimble_fns), function(n) is_nimble_function(get(n, envir = globalenv())), logical(1))))
  stopifnot(abs(get("dfoo", envir = globalenv())(0.5, 0, log = 1) - dnorm(0.5, 0, 1, log = TRUE)) < 1e-12)
  rm(list = names(f$nimble_fns), envir = globalenv())
}

cat("test_nimble_parallel_parts.R: all passed\n")
