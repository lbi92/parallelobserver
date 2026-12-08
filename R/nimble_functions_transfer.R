# Getting the user's own objects into the worker processes of
# nimbleMCMC_parallel(): model switches and other values, R functions,
# packages, and nimbleFunctions (own distributions, functions, samplers).
#
# nimbleFunctions cannot be sent to another R process as they are: they
# depend on a class that nimble defines only in the session where the
# nimbleFunction was made (tested: '"nfRefClass_R_GlobalEnv15" is not a
# defined class'). But every nimbleFunction keeps the parts it was defined
# from, so the worker can define it again with nimble's own
# nimbleFunction() (tested: identical chains). The parts:
#   run-only nimbleFunction (e.g. a distribution dHN): argument types,
#     return type and code, stored in its nfMethodRCobject;
#   nimbleFunction with setup (e.g. a sampler): setup, run, methods,
#     contains (and buildDerivs, name), stored in its environment;
#   virtual nimbleFunction (nimbleFunctionVirtual): run, methods, contains.
# Reading these parts uses nimble internals that are not exported. If a
# nimbleFunction cannot be read, nimbleMCMC_parallel() says so and the user
# can define it in the workers with `worker_setup` instead.

# Base classes defined by nimble itself are found there by name.
nimble_base_class_name <- function(x) {
  if (is.null(x)) return(NULL)
  ns <- asNamespace("nimble")
  for (nm in c("sampler_BASE", "nimbleFunctionVirtual")) {
    if (exists(nm, envir = ns, inherits = FALSE) && identical(get(nm, envir = ns), x)) return(nm)
  }
  NULL
}

is_nimble_function <- function(x) {
  is.function(x) && !is.null(environment(x)) &&
    (exists("nfMethodRCobject", envir = environment(x), inherits = FALSE) ||
       (exists("generatorFunction", envir = environment(x), inherits = FALSE) &&
          exists("nfRefClassDef", envir = environment(x), inherits = FALSE)))
}

# The parts of one nimbleFunction, as plain R objects that can be sent to
# a worker. `contains_of` returns the user's own base class object (if any)
# so it can be captured too.
capture_nimble_function <- function(f, name) {
  e <- environment(f)
  keep_name <- function(n) if (is.character(n) && length(n) == 1 && !is.na(n) &&
                                 !grepl("^nfRefClass_", n)) n else NULL  # auto names are not kept
  if (exists("nfMethodRCobject", envir = e, inherits = FALSE)) {
    o <- get("nfMethodRCobject", envir = e)
    run <- function() NULL
    formals(run) <- as.list(o$argInfo)
    code <- o$code
    body(run) <- as.call(c(as.name("{"), list(call("returnType", o$returnType)),
                           if (is.call(code) && identical(code[[1]], as.name("{"))) as.list(code)[-1] else list(code)))
    environment(run) <- globalenv()
    bd <- tryCatch(o$buildDerivs, error = function(err) FALSE)
    return(list(kind = "run", name = name, run = run,
                buildDerivs = if (is.logical(bd) && length(bd) == 1 && !is.na(bd)) bd else FALSE))
  }
  get_e <- function(v, default = NULL) if (exists(v, envir = e, inherits = FALSE)) get(v, envir = e) else default
  contains <- get_e("contains")
  part <- list(name = name, run = get_e("run"), methods = get_e("methods", list()),
               user_name = keep_name(get_e("name")),
               contains_nimble = nimble_base_class_name(contains), contains_user = NULL)
  if (!is.null(contains) && is.null(part$contains_nimble)) part$contains_object <- contains
  if (isTRUE(get_e("virtual"))) {
    part$kind <- "virtual"
    part$methodControl <- get_e("methodControl", list())
  } else {
    part$kind <- "setup"
    part$setup <- get_e("setup")
    bd <- get_e("buildDerivs", list())
    part$buildDerivs <- if (is.null(bd)) list() else bd
  }
  part
}

# Runs ON THE WORKER (sent with the job; must only use base R and nimble).
# Defines the captured nimbleFunctions again in the worker's global
# environment: base classes first, then the others in reverse order of
# finding (a nimbleFunction is found before the ones it uses, so those are
# defined before it).
rebuild_nimble_functions <- function(parts) {
  virtual <- vapply(parts, function(p) p$kind == "virtual", logical(1))
  order <- c(rev(which(virtual)), rev(which(!virtual)))
  for (i in order) {
    p <- parts[[i]]
    contains <- if (!is.null(p$contains_nimble)) get(p$contains_nimble, envir = asNamespace("nimble"))
                else if (!is.null(p$contains_user)) get(p$contains_user, envir = globalenv())
                else NULL
    obj <- switch(p$kind,
      run = nimble::nimbleFunction(run = p$run, buildDerivs = p$buildDerivs),
      virtual = do.call(nimble::nimbleFunctionVirtual,
                        c(list(contains = contains, run = p$run, methods = p$methods),
                          if (length(p$methodControl)) list(methodControl = p$methodControl),
                          if (!is.null(p$user_name)) list(name = p$user_name))),
      setup = do.call(nimble::nimbleFunction,
                      c(list(setup = p$setup, run = p$run, methods = p$methods, contains = contains),
                        if (length(p$buildDerivs)) list(buildDerivs = p$buildDerivs),
                        if (!is.null(p$user_name)) list(name = p$user_name))))
    assign(p$name, obj, envir = globalenv())
  }
  invisible(names(parts))
}

# --- finding what the workers need ------------------------------------------

# Names used in a piece of code (symbols and character strings, e.g. a
# sampler given as type = "my_sampler").
code_names <- function(x) {
  out <- character(0)
  walk <- function(e) {
    if (is.symbol(e)) {
      s <- as.character(e)
      if (nzchar(s)) out <<- c(out, s)
    } else if (is.character(e)) {
      out <<- c(out, e[!is.na(e) & nzchar(e) & nchar(e) < 200])
    } else if (is.call(e) || is.expression(e) || (is.list(e) && !is.data.frame(e))) {
      for (el in as.list(e)) if (!missing(el)) walk(el)
    } else if (is.function(e)) {
      walk(formals(e)); walk(body(e))
    }
  }
  walk(x)
  unique(out)
}

# Where `name` is found when looking from `env` up to (and including) the
# global environment: the environment, or NULL. Packages are not searched
# here (see package_of()).
find_user_object <- function(name, env) {
  while (!identical(env, emptyenv())) {
    if (exists(name, envir = env, inherits = FALSE)) return(env)
    if (identical(env, globalenv())) return(NULL)
    env <- parent.env(env)
  }
  NULL
}

# The attached package (other than base R's and nimble) a function comes
# from, or NULL.
package_of <- function(name) {
  if (!exists(name, envir = globalenv(), mode = "function")) return(NULL)
  ns <- environmentName(environment(get(name, envir = globalenv(), mode = "function")))
  standard <- c("base", "stats", "utils", "methods", "graphics", "grDevices", "datasets",
                "parallel", "tools", "compiler", "nimble", "coda", "R_GlobalEnv", "")
  if (ns %in% standard || !paste0("package:", ns) %in% search()) NULL else ns
}

# Everything the workers need, found from the model code and the user's
# functions (inits, configure, worker_setup), looked up in `env`:
#   values       objects referenced (not the constants / data, which are sent anyway)
#   nimble_fns   captured nimbleFunctions (also those they use, and the
#                r/p/q functions belonging to a distribution d...)
#   packages     attached packages that referenced functions come from
#   unreadable   nimbleFunctions that could not be captured
# `export`: extra names to send (in case something is missed).
collect_worker_objects <- function(code, fns, env, skip = character(0), export = character(0)) {
  values <- list(); nfs <- list(); packages <- character(0); unreadable <- character(0)
  todo <- unique(c(code_names(code), unlist(lapply(fns, function(f) if (is.null(f)) NULL else code_names(f))),
                   export))
  done <- character(0)
  while (length(todo)) {
    nm <- todo[1]; todo <- todo[-1]
    if (nm %in% done) next
    done <- c(done, nm)
    if (nm %in% skip && !nm %in% export) next
    where <- find_user_object(nm, env)
    if (is.null(where)) {
      p <- package_of(nm)
      if (!is.null(p)) packages <- union(packages, p)
      next
    }
    obj <- get(nm, envir = where)
    if (is_nimble_function(obj)) {
      part <- tryCatch(capture_nimble_function(obj, nm), error = function(e) NULL)
      if (is.null(part)) { unreadable <- c(unreadable, nm); next }
      if (!is.null(part$contains_object)) {
        # the user's own base class: find its name and capture it too
        base_nm <- NULL
        for (cand in setdiff(ls(where), nm)) {
          if (identical(get(cand, envir = where), part$contains_object)) { base_nm <- cand; break }
        }
        part$contains_object <- NULL
        if (is.null(base_nm)) { unreadable <- c(unreadable, nm); next }
        part$contains_user <- base_nm
        todo <- c(base_nm, todo)
      }
      nfs[[nm]] <- part
      # names used inside it, and the r/p/q partners of a distribution
      inner <- code_names(part[intersect(names(part), c("run", "setup", "methods"))])
      if (grepl("^d", nm)) inner <- c(inner, paste0(c("r", "p", "q"), substring(nm, 2)))
      todo <- c(todo, setdiff(inner, done))
    } else if (is.function(obj) && !identical(environment(obj), globalenv()) &&
                 isNamespace(topenv(environment(obj)))) {
      p <- package_of(nm)
      if (!is.null(p)) packages <- union(packages, p)
    } else {
      values[[nm]] <- obj
      # an R function of the user's may use further objects
      if (is.function(obj)) todo <- c(todo, setdiff(code_names(obj), done))
    }
  }
  list(values = values, nimble_fns = nfs, packages = packages, unreadable = unique(unreadable))
}
