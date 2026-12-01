#@args mode, output directory, [package names]
#@desc Measure combined test coverage of TractoR's core packages and experiment scripts. The "instrument" mode installs the named core packages (by default all of them) into a "lib" subdirectory of the output directory, instruments them using covr::instrument_packages(), and writes a suitable value for the TRACTOR_LIBRARY environment variable to a "library" file there. Any TractoR process subsequently run with that library path and COVR_TRACE_DIR set to the "traces" subdirectory will record its coverage on exit, including that of the experiment script it runs. The "report" mode then merges the traces, prints a summary, and writes per-file results, the merged coverage object and a JSON file in Codecov's format into the output directory. Requires covr 4.0.0 or later.
#@nohistory TRUE

runExperiment <- function ()
{
    requireArguments("mode", "output directory")
    mode <- match.arg(Arguments[1], c("instrument","report"))
    outDir <- expandFileName(Arguments[2])
    lib <- file.path(outDir, "lib")
    traceDir <- file.path(outDir, "traces")
    root <- normalizePath(Sys.getenv("TRACTOR_HOME"))

    if (!requireNamespace("covr",quietly=TRUE) || utils::packageVersion("covr") < "4.0.0")
        report(OL$Error, "Version 4.0.0 or later of the \"covr\" package is required for coverage testing")
    
    if (mode == "instrument")
    {
        packages <- Arguments[-(1:2)]
        if (length(packages) == 0)
            packages <- basename(dirname(Sys.glob(file.path(root, "tractor.*", "DESCRIPTION"))))
        
        dir.create(lib, recursive=TRUE, showWarnings=FALSE)
        dir.create(traceDir, showWarnings=FALSE)
        
        for (name in packages)
        {
            cat(paste0("Installing package \"", name, "\"... "))
            # A failed installation only produces a warning, so promote it
            tryCatch(utils::install.packages(file.path(root,name), lib=lib, repos=NULL, type="source", quiet=TRUE, INSTALL_opts=c("--with-keep.source","--with-keep.parse.data","--no-multiarch")),
                warning=function(w) report(OL$Error, "Installation of package \"", name, "\" failed: ", conditionMessage(w)))
            cat("OK\n")
        }
        
        # With no default trace directory, the packages only record coverage
        # when COVR_TRACE_DIR is set. Experiment scripts may fork using the
        # "parallel" package, which the core packages don't import, so the
        # fix for that is requested explicitly
        cat("Instrumenting packages... ")
        options(covr.fix_parallel_mcexit=TRUE)
        covr::instrument_packages(packages, lib, trace_dir=NULL)
        cat("OK\n")
        
        # The library path needs to include covr and its dependencies, wherever they are
        libs <- dirname(vapply(loadedNamespaces(), find.package, "", quiet=TRUE))
        libs <- setdiff(libs[libs != "."], .Library)
        tractorLibs <- strsplit(Sys.getenv("TRACTOR_LIBRARY"), .Platform$path.sep, fixed=TRUE)[[1]]
        writeLines(paste(unique(c(lib, tractorLibs, libs)), collapse=.Platform$path.sep), file.path(outDir,"library"))
    }
    else
    {
        # Package coverage, including packages that were never loaded
        packageCoverage <- covr::trace_coverage(traceDir, lib=lib, relative_path=FALSE)
        
        # Experiment script coverage, as saved by bootstrapExperiment()
        experimentFiles <- list.files(traceDir, "^tractor_experiment_", full.names=TRUE)
        counters <- c(unclass(packageCoverage), unlist(lapply(experimentFiles, function(f) unclass(readRDS(f))), recursive=FALSE))
        
        # The absolute, normalised path to a counter's source file
        sourceFile <- function (x)
        {
            srcfile <- attr(x$srcref, "srcfile")
            path <- srcfile$filename
            if (!grepl("^/", path) && !is.null(srcfile$wd))
                path <- file.path(srcfile$wd, path)
            return (normalizePath(path, mustWork=FALSE))
        }
        
        # Experiment scripts that were never run have no counters, so we
        # measure the coverage of their functions without running them, to
        # count them as uncovered
        scripts <- normalizePath(list.files(file.path(root,"share","tractor","experiments"), "\\.R$", full.names=TRUE))
        for (script in setdiff(scripts, vapply(counters, sourceFile, "")))
        {
            # Only function definitions are evaluated, to avoid side-effects
            env <- new.env()
            for (expr in parse(script, keep.source=TRUE))
            {
                if (is.call(expr) && as.character(expr[[1]]) %in% c("<-","=") && is.call(expr[[3]]) && identical(expr[[3]][[1]], as.name("function")))
                    eval(expr, env)
            }
            counters <- c(counters, unclass(covr::with_coverage(NULL, env=env)))
        }
        
        # Normalise file names, which may contain relative elements, and drop
        # sources outside the core packages and standard experiment scripts
        files <- vapply(counters, sourceFile, "")
        for (i in seq_along(counters))
            assign("filename", files[i], envir=attr(counters[[i]]$srcref,"srcfile"))
        relativeFiles <- ifelse(startsWith(files, paste0(root,"/")), substring(files, nchar(root)+2L), "")
        keep <- relativeFiles %~% "^(tractor\\.\\w+/R|share/tractor/experiments)/"
        counters <- counters[keep]
        files <- files[keep]
        
        # Merge counters for the same code, which can come from several runs
        # (and paths to scripts may originally have differed), summing counts
        keys <- paste(files, vapply(counters, function(x) paste(as.integer(x$srcref),collapse=":"), ""))
        totals <- tapply(vapply(counters, function(x) as.numeric(x$value), 0), keys, sum)
        counters <- counters[!duplicated(keys)]
        names(counters) <- keys[!duplicated(keys)]
        for (key in names(counters))
            counters[[key]]$value <- totals[[key]]
        
        # Reuse the attributes of covr's own coverage object
        attribs <- attributes(packageCoverage)
        attribs$names <- names(counters)
        attributes(counters) <- attribs
        saveRDS(counters, file.path(outDir,"coverage.rds"))
        
        # Line-level hit counts
        lines <- covr::tally_coverage(counters, by="line")
        lines$filename <- ifelse(startsWith(lines$filename, paste0(root,"/")), substring(lines$filename, nchar(root)+2L), lines$filename)
        lines$covered <- lines$value > 0
        lines$component <- ifelse(startsWith(lines$filename,"share/"), "experiments", sub("/.*$", "", lines$filename))
        
        summarise <- function (groups)
        {
            result <- data.frame(lines=as.vector(table(groups)), covered=as.vector(tapply(lines$covered, groups, sum)), row.names=sort(unique(groups)))
            result$percent <- round(100 * result$covered / result$lines, 1)
            return (result)
        }
        
        byComponent <- summarise(lines$component)
        byFile <- summarise(lines$filename)
        byFile <- byFile[order(byFile$percent, rownames(byFile)),]
        
        cat("Combined test coverage:\n\n")
        print(rbind(byComponent, total=data.frame(lines=nrow(lines), covered=sum(lines$covered), percent=round(100*mean(lines$covered),1))))
        
        sink(file.path(outDir, "coverage.txt"))
        print(byFile)
        sink()
        
        # Codecov's JSON format: {"coverage": {"<path>": {"<line>": <hits>, ...}, ...}}
        json <- lapply(split(lines, lines$filename), function(x) {
            x <- x[order(x$line),]
            as.list(structure(x$value, names=x$line))
        })
        writeLines(jsonlite::toJSON(list(coverage=json), auto_unbox=TRUE, digits=NA), file.path(outDir,"codecov.json"))
        
        cat(paste0("\nPer-file results written to ", file.path(outDir,"coverage.txt"), "\n"))
    }
}
