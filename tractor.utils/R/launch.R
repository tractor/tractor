#' Read a user's default options for the tractor command
#'
#' This function reads the user's defaults for options to the `tractor`
#' command from a configuration file, by default `~/.tractor/config`. This
#' file sets variables using a simple subset of `bash` syntax, one per line,
#' as in `verbose_level=2`, for historical reasons. Values of on/off options
#' are given as 1 or 0. Comments starting with `#` are ignored, as are any
#' variables not recognised.
#'
#' @param fileName The path to the configuration file.
#' @return A named list of default values, keyed by the long-form names of
#'   the corresponding options to the `tractor` command. The list is empty if
#'   the file does not exist.
#' @author Jon Clayden
#' @export
tractorDefaults <- function (fileName = file.path(Sys.getenv("HOME"), ".tractor", "config"))
{
    if (!file.exists(fileName))
        return (list())
    
    lines <- readLines(fileName, warn=FALSE) %~|% "^\\s*\\w+="
    match <- ore.search("^\\s*(\\w+)=\\s*([\"']?)(.*?)\\2\\s*(#.*)?$", lines, simplify=FALSE)
    values <- sapply(match, function(m) if (is.null(m)) NA_character_ else m[,3])
    names(values) <- sapply(match, function(m) if (is.null(m)) "" else m[,1])
    
    # Variable names used in the file, mapped to the corresponding options
    flags <- c(show_options="options", keep_log="log", quiet="quiet", profile_performance="profile", batch_mode="batch")
    others <- c(verbose_level="verbose", working_dir="workdir", config_file="config")
    
    defaults <- list()
    for (name in intersect(names(values), names(flags)))
        defaults[[flags[[name]]]] <- (values[[name]] != "0")
    for (name in intersect(names(values), names(others)))
        defaults[[others[[name]]]] <- values[[name]]
    if ("write_history" %in% names(values))
        defaults$nohistory <- (values[["write_history"]] == "0")
    
    return (defaults)
}

#' Launch an experiment script, as the tractor command does
#'
#' This function locates and runs a TractoR experiment script by name, with
#' the conveniences provided by the `tractor` command around the core work done
#' by [bootstrapExperiment()]. These include reporting deprecation, logging
#' output to a file, counting warnings and errors, writing a history log and
#' summarising performance profiling. The R session is not ended, and any
#' state changed while running the experiment, such as the working directory,
#' is restored.
#'
#' @param script The name of the experiment script, with or without the `.R`
#'   extension. It is located using [findExperiment()].
#' @param args A character vector of arguments to the experiment, including
#'   any `name:value` configuration pairs. These are passed on unmodified.
#' @param workingDirectory The working directory for the experiment, which
#'   will be created if necessary.
#' @param verbosity An integer between 0 and 3, giving the verbosity of
#'   output, from least to most.
#' @param configFiles A character vector of paths to YAML configuration files,
#'   or `NULL`. Elements may also contain several paths separated by colons.
#' @param log Logical value: if `TRUE`, output is written to a log file in the
#'   working directory as well as to the console.
#' @param batch Logical value: if `TRUE`, output is shown only once the
#'   experiment has finished.
#' @param history Logical value: if `TRUE`, the equivalent `tractor` command is
#'   written to a history log in the working directory, unless the experiment
#'   script itself suppresses this.
#' @param quiet Logical value: if `TRUE`, this function produces no output of
#'   its own, although the experiment may.
#' @param profile Logical value: if `TRUE`, the experiment's performance is
#'   profiled, and a summary written to the working directory.
#' @param describe Logical value: if `TRUE`, the experiment is not run, and its
#'   options are described instead, using [describeExperiment()].
#' @param userConfig Logical value: if `TRUE`, the default, any personal
#'   configuration file for the experiment in `~/.tractor` is used.
#' @param parallelisationFactor An integer giving the number of cores to
#'   parallelise over (see [bootstrapExperiment()]).
#' @return An integer status, invisibly: 0 if the experiment completed without
#'   errors, and 1 otherwise.
#' @author Jon Clayden
#' @export
launchExperiment <- function (script, args = NULL, workingDirectory = ".", verbosity = 1L, configFiles = NULL, log = FALSE, batch = FALSE, history = TRUE, quiet = FALSE, profile = FALSE, describe = FALSE, userConfig = TRUE, parallelisationFactor = 1L)
{
    tell <- function (...) { if (!quiet) cat(..., "\n", sep="", file=stderr()) }
    
    verbosity <- as.integer(verbosity)
    if (length(verbosity) != 1 || !(verbosity %in% 0:3))
    {
        tell("Error: Verbosity level must be between 0 and 3")
        return (invisible(1L))
    }
    
    # The shell version of the tractor command sent all of R's output to
    # stdout, and some scripts rely on that, so reportr is told to do likewise
    oldOptions <- options(reportrOutputLevel=getOption("reportrOutputLevel"), reportrStderrLevel=Inf)
    on.exit(options(oldOptions))
    setOutputLevel(OL[[c("Warning","Info","Verbose","Debug")[verbosity+1L]]])
    
    # Experiments and child processes use these environment variables
    oldEnv <- Sys.getenv(c("COLUMNS","TRACTOR_FLAGS","TRACTOR_COMMANDLINE","verbose_level"), unset=NA)
    on.exit({
        Sys.unsetenv(names(oldEnv)[is.na(oldEnv)])
        if (any(!is.na(oldEnv)))
            do.call(Sys.setenv, as.list(oldEnv[!is.na(oldEnv)]))
    }, add=TRUE)
    if (is.na(oldEnv[["COLUMNS"]]))
        Sys.setenv(COLUMNS=terminalWidth())
    
    script <- ensureFileSuffix(script, NULL, strip="R")
    args <- as.character(args)
    scriptFile <- tryCatch(findExperiment(script), error=function(e) NULL)
    if (is.null(scriptFile))
    {
        cat("Error: Script file \"", script, ".R\" not found\n", sep="", file=stderr())
        return (invisible(1L))
    }
    
    if (describe)
    {
        describeExperiment(scriptFile, as.integer(Sys.getenv("COLUMNS")))
        return (invisible(0L))
    }
    
    scriptLines <- readLines(scriptFile, warn=FALSE)
    if (any(scriptLines %~% "\\#\\@deprecation\\s+(.+)$"))
        tell("NOTE: ", groups(ore.lastmatch())[1])
    if (any(scriptLines %~% ore("\\#\\@nohistory\\s+TRUE",options="i")))
        history <- FALSE
    
    # Configuration files, with any personal default for this script first
    personalConfig <- file.path(Sys.getenv("HOME"), ".tractor", ensureFileSuffix(script,"yaml"))
    if (userConfig && file.exists(personalConfig))
        configFiles <- c(personalConfig, configFiles)
    
    workingDirectory <- ore.subst("(.)/$", "\\1", workingDirectory)
    if (!file.exists(workingDirectory))
        dir.create(workingDirectory, recursive=TRUE)
    workingDirectory <- normalizePath(workingDirectory)
    originalDirectory <- getwd()
    on.exit(setwd(originalDirectory), add=TRUE)
    on.exit(suppressWarnings(rm(list=c("Arguments","ConfigVariables"), envir=globalenv())), add=TRUE)
    
    # The equivalent command line, which is also recorded in the history log
    quote <- function (x) ifelse(x %~% "^[\\w@%+=:,./-]+$", x, shQuote(x))
    flags <- c(if (!history) "-z", if (quiet) "-q", if (!userConfig) "-i", "-v", verbosity)
    command <- implode(c("tractor", flags, if (workingDirectory != originalDirectory) c("-w",quote(workingDirectory)), if (length(configFiles) > 0) paste("-c",quote(configFiles)), script, quote(args)), sep=" ")
    Sys.setenv(TRACTOR_FLAGS=implode(flags,sep=" "), TRACTOR_COMMANDLINE=implode(c("tractor",script,args),sep=" "), verbose_level=verbosity)
    
    # Messages are counted as they are reported, which also catches those
    # that end up being fatal
    counts <- c(warnings=0L, errors=0L)
    counter <- function (text, level, condition)
    {
        if (level >= OL$Error)
            counts[["errors"]] <<- counts[["errors"]] + 1L
        else if (level == OL$Warning)
            counts[["warnings"]] <<- counts[["warnings"]] + 1L
    }
    oldTargets <- setOutputTargets(counter=toFunction(counter), add=TRUE)
    on.exit(setOutputTargets(oldTargets), add=TRUE)
    
    # A log file captures standard output, which includes all reportr
    # messages. In batch mode it captures everything, and is shown once the
    # experiment is finished
    logConnection <- NULL
    closeLog <- function ()
    {
        if (!is.null(logConnection))
        {
            sink()
            close(logConnection)
            logConnection <<- NULL
        }
    }
    if (log || batch)
    {
        if (log)
        {
            ploughId <- Sys.getenv("TRACTOR_PLOUGH_ID", unset=NA)
            logFile <- file.path(workingDirectory, es("tractor_#{script}#{ifelse(is.na(ploughId),'',paste0('.',ploughId))}.log"))
        }
        else
            logFile <- tempfile("tractor", fileext=".log")
        
        logConnection <- file(logFile, "w")
        on.exit(closeLog(), add=TRUE)
        if (!log)
            on.exit(unlink(logFile), add=TRUE)
        sink(logConnection, split=!batch)
        if (batch)
            setOutputTargets(log=toFile(logConnection), counter=toFunction(counter))
    }
    
    tell("Starting TractoR environment...")
    
    # Fatal errors invoke the "abort" restart once they have been reported, so
    # providing one here allows the experiment to fail without ending the
    # session before the summary and history are written. The handlers mark the
    # point from which reportr measures the depth of the stack
    withRestarts(withReportrHandlers(bootstrapExperiment(scriptFile, workingDirectory, getOutputLevel(), configFiles, parallelisationFactor=parallelisationFactor, profile=profile, standalone=FALSE, arguments=args)), abort=function() NULL)
    
    closeLog()
    if (batch)
        writeLines(readLines(logFile), stdout())
    
    if (history)
    {
        # The history log used to have an underscore in its name
        if (file.exists(file.path(workingDirectory, "tractor_history.log")))
            file.rename(file.path(workingDirectory, "tractor_history.log"), file.path(workingDirectory, "tractor-history.log"))
        cat(es("[#{date()}] #{command} [#{counts[['warnings']]}W/#{counts[['errors']]}E]\n"), file=file.path(workingDirectory,"tractor-history.log"), append=TRUE)
    }
    
    if (profile)
    {
        profileFile <- file.path(workingDirectory, "tractor-Rprof.out")
        system2(file.path(R.home("bin"),"R"), c("CMD","Rprof",shQuote(profileFile)), stdout=file.path(workingDirectory,ensureFileSuffix(script,"Rprof")))
        unlink(profileFile)
    }
    
    tell("Experiment completed with ", counts[["warnings"]], " warning(s) and ", counts[["errors"]], " error(s)")
    
    return (invisible(as.integer(counts[["errors"]] > 0)))
}

# The width of the terminal. R doesn't set the "width" option from the
# terminal when running a script, and shells don't usually export COLUMNS
terminalWidth <- function ()
{
    columns <- Sys.getenv("COLUMNS")
    if (!(columns %~% "^\\d+$") && isatty(stdout()) && nzchar(Sys.which("tput")))
        columns <- suppressWarnings(tryCatch(system2("tput", "cols", stdout=TRUE, stderr=FALSE), error=function(e) ""))
    if (length(columns) == 1 && columns %~% "^\\d+$" && as.integer(columns) > 0)
        return (as.integer(columns))
    else
        return (getOption("width"))
}
