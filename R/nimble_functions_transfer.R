# =============================================================================
# nimble_functions_transfer.R - what the workers of nimbleMCMC_parallel() need
# =============================================================================
# Created: 2026-12-08
# Author:  Lukas Bierhoff
#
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
#
# What is inside:
#   nimble_base_class_name()     name of a base class nimble defines itself
#   is_nimble_function()         is this object a nimbleFunction?
#   capture_nimble_function()    a nimbleFunction's parts as plain R objects
#   rebuild_nimble_functions()   defines them again (runs in the worker)
#   code_names()                 all names used in a piece of code
#   find_user_object()           where the user's object of that name is
#   package_of()                 the attached package a function comes from
#   collect_worker_objects()     everything the workers need, found from the
#                                model code and the user's functions
# =============================================================================

# Base classes defined by nimble itself are found there by name.
# x: the base class object of a nimbleFunction (its `contains`), or NULL.
# Returns "sampler_BASE" or "nimbleFunctionVirtual" when x is one of
# nimble's, else NULL (then it is the user's own base class).
nimble_base_class_name <- function(x) {
  if (is.null(x)) return(NULL)
  # ns: nimble's namespace
  ns <- asNamespace("nimble")
  for (nm in c("sampler_BASE", "nimbleFunctionVirtual")) {
    if (exists(nm, envir = ns, inherits = FALSE) && identical(get(nm, envir = ns), x)) return(nm)
  }
  NULL
}

# Is x a nimbleFunction (made by nimbleFunction() or
# nimbleFunctionVirtual())? Recognised by what nimble keeps in the
# function's environment: nfMethodRCobject (run-only functions) or
# generatorFunction and nfRefClassDef (functions with setup, virtual ones).
is_nimble_function <- function(x) {
  is.function(x) && !is.null(environment(x)) &&
    (exists("nfMethodRCobject", envir = environment(x), inherits = FALSE) ||
       (exists("generatorFunction", envir = environment(x), inherits = FALSE) &&
          exists("nfRefClassDef", envir = environment(x), inherits = FALSE)))
}

# The parts of one nimbleFunction, as plain R objects that can be sent to
# a worker.
# f: the nimbleFunction; name: the name it has in the user's session.
# Returns a list with kind ("run", "setup" or "virtual"), name, and the
# parts for that kind (see the header). When f is based on the user's own
# base class, `contains_object` holds that class, so the caller can find
# its name and capture it too.
capture_nimble_function <- function(f, name) {
  # e: the function's environment, where nimble keeps its parts
  e <- environment(f)
  # keep_name(n): the name the user gave with nimbleFunction(name = ),
  # or NULL (names nimble made up itself are not kept)
  keep_name <- function(n) if (is.character(n) && length(n) == 1 && !is.na(n) &&
                                 !grepl("^nfRefClass_", n)) n else NULL  # auto names are not kept
  if (exists("nfMethodRCobject", envir = e, inherits = FALSE)) {
    # run-only nimbleFunction. o: nimble's description of its run function;
    # run: the function rebuilt from it (arguments with their types, then
    # returnType(), then the code); bd: buildDerivs (derivatives) setting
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
  # nimbleFunction with setup, or virtual. get_e(v): the part v from its
  # environment (default when missing); contains: its base class;
  # part: the result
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
    # bd: buildDerivs setting (derivatives), an empty list when not used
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
# parts: named list of capture_nimble_function() results. Returns their
# names (invisibly).
rebuild_nimble_functions <- function(parts) {
  # virtual: which parts are base classes; order: the order to define them
  virtual <- vapply(parts, function(p) p$kind == "virtual", logical(1))
  order <- c(rev(which(virtual)), rev(which(!virtual)))
  for (i in order) {
    # p: one nimbleFunction's parts; contains: its base class object (one
    # of nimble's, or the user's, defined before it); obj: the new
    # nimbleFunction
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
# sampler given as type = "my_sampler"). Goes through calls, expressions,
# lists and functions (their arguments and body).
# x: code (e.g. nimbleCode()), a function, or a list of them. Returns the
# names, each once. (Local variable names of functions are included too;
# they are looked up like any other name, which at most sends a small
# object that is not needed.)
code_names <- function(x) {
  # out: the names found; walk(e): adds the names in e
  out <- character(0)
  walk <- function(e) {
    if (is.symbol(e)) {
      s <- as.character(e)
      if (nzchar(s)) out <<- c(out, s)
    } else if (is.character(e)) {
      # strings: possible names (very long ones are text, not names)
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
# from, or NULL. The workers load that package with library().
# name: a function name as used in the code.
package_of <- function(name) {
  if (!exists(name, envir = globalenv(), mode = "function")) return(NULL)
  # ns: the name of the package (namespace) the function belongs to;
  # standard: packages the workers have anyway (or need not load)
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
# code: the model code; fns: list of the user's functions (NULL entries
# allowed); env: where to look (the user's environment, up to the global
# one); skip: names not to send (the names of constants and data);
# `export`: extra names to send (in case something is missed); names that
# do not exist give a warning (most likely a typo).
collect_worker_objects <- function(code, fns, env, skip = character(0), export = character(0)) {
  # unknown: export names that do not exist in env (or its parents)
  unknown <- export[!vapply(export, exists, logical(1), envir = env)]
  if (length(unknown)) {
    warning("parallelobserver: not found, so not sent to the workers (export = ...): ",
            paste(unknown, collapse = ", "), call. = FALSE)
  }
  # the four results, filled below
  values <- list(); nfs <- list(); packages <- character(0); unreadable <- character(0)
  # todo: names still to look up; done: names already looked up
  todo <- unique(c(code_names(code), unlist(lapply(fns, function(f) if (is.null(f)) NULL else code_names(f))),
                   export))
  done <- character(0)
  while (length(todo)) {
    # nm: the next name
    nm <- todo[1]; todo <- todo[-1]
    if (nm %in% done) next
    done <- c(done, nm)
    if (nm %in% skip && !nm %in% export) next
    # where: the environment the user's object is in (NULL: not the user's;
    # then maybe a function from an attached package)
    where <- find_user_object(nm, env)
    if (is.null(where)) {
      p <- package_of(nm)
      if (!is.null(p)) packages <- union(packages, p)
      next
    }
    # obj: the user's object
    obj <- get(nm, envir = where)
    if (is_nimble_function(obj)) {
      # part: its parts (NULL when they cannot be read)
      part <- tryCatch(capture_nimble_function(obj, nm), error = function(e) NULL)
      if (is.null(part)) { unreadable <- c(unreadable, nm); next }
      if (!is.null(part$contains_object)) {
        # the user's own base class: find its name (base_nm; cand: each
        # object in the same environment) and capture it too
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
      # names used inside it (inner), and the r/p/q partners of a distribution
      inner <- code_names(part[intersect(names(part), c("run", "setup", "methods"))])
      if (grepl("^d", nm)) inner <- c(inner, paste0(c("r", "p", "q"), substring(nm, 2)))
      todo <- c(todo, setdiff(inner, done))
    } else if (is.function(obj) && !identical(environment(obj), globalenv()) &&
                 isNamespace(topenv(environment(obj)))) {
      # a package's function found under the user's name: load the package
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
