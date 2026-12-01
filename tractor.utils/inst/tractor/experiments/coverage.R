#@args mode, output directory, [package names]
#@desc Measure combined test coverage of TractoR's core packages and experiment scripts. The "instrument" mode installs the named core packages (by default all of them) into a "lib" subdirectory of the output directory, instruments them using covr::instrument_packages(), and writes a suitable value for the TRACTOR_LIBRARY environment variable to a "library" file there. Any TractoR process subsequently run with that library path and COVR_TRACE_DIR set to the "traces" subdirectory will record its coverage on exit, including that of the experiment script it runs. The "report" mode then merges the traces, prints a summary, and writes per-file results, the merged coverage object, an LCOV file and a coverage badge into the output directory (plus a summary for GitHub Actions, if running there). If CompiledCode:true is given when instrumenting, C and C++ code is also built with gcov instrumentation (from a copy of each package's source, in a "src" subdirectory), and reported on using the "gcov" program. Requires covr 4.0.0 or later.
#@nohistory TRUE

# Line-level coverage of the compiled code in packages built from the given
# copies of their source, using gcov
compiledCoverage <- function (copies)
{
    result <- data.frame(filename=character(0), line=integer(0), value=numeric(0))
    if (length(copies) == 0)
        return (result)
    
    gcov <- Sys.which("gcov")
    if (gcov == "")
        report(OL$Error, "The \"gcov\" program is needed to report on the coverage of compiled code")
    
    for (copy in copies)
    {
        name <- basename(copy)
        srcDir <- normalizePath(file.path(copy, "src"))
        sources <- list.files(srcDir, "\\.(c|cc|cpp)$")
        sources <- sources[file.exists(file.path(srcDir, sub("\\.\\w+$", ".gcno", sources))) & sources != "RcppExports.cpp"]
        
        # Each source file is processed separately, so that reports for any
        # headers they share don't overwrite each other
        for (source in sources)
        {
            # gcov needs to run where the code was compiled, to find it
            gcovDir <- file.path(dirname(dirname(copy)), "gcov", name, source)
            dir.create(gcovDir, recursive=TRUE, showWarnings=FALSE)
            oldWorkingDir <- setwd(srcDir)
            system2(gcov, c("-p", shQuote(source)), stdout=FALSE, stderr=FALSE)
            setwd(oldWorkingDir)
            reports <- list.files(srcDir, "\\.gcov$")
            file.rename(file.path(srcDir,reports), file.path(gcovDir,reports))
            
            for (gcovFile in list.files(gcovDir, "\\.gcov$", full.names=TRUE))
            {
                # Lines take the form "<count>:<line number>:<code>", with
                # count "-" for non-code lines and "#####" etc. for unrun ones
                text <- readLines(gcovFile, warn=FALSE)
                sourcePath <- sub("^\\s*-:\\s*0:Source:", "", grep("^\\s*-:\\s*0:Source:", text, value=TRUE)[1])
                if (!grepl("^/", sourcePath))
                    sourcePath <- file.path(srcDir, sourcePath)
                sourcePath <- normalizePath(sourcePath, mustWork=FALSE)
                # Files in subdirectories (vendored libraries) are excluded
                if (dirname(sourcePath) != srcDir || basename(sourcePath) == "RcppExports.cpp")
                    next
                
                fields <- regmatches(text, regexec("^\\s*([^:]+):\\s*([0-9]+):", text))
                counts <- trimws(vapply(fields, function(x) if (length(x) == 3) x[2] else "-", ""))
                lineNumbers <- as.integer(vapply(fields, function(x) if (length(x) == 3) x[3] else "0", ""))
                code <- (counts != "-" & lineNumbers > 0)
                if (!any(code))
                    next
                values <- suppressWarnings(as.numeric(gsub("[^0-9]", "", counts[code])))
                values[is.na(values)] <- 0
                result <- rbind(result, data.frame(filename=file.path(name,"src",substring(sourcePath,nchar(srcDir)+2L)), line=lineNumbers[code], value=values))
            }
        }
    }
    
    # Sum over the reports from different source files
    if (nrow(result) == 0)
        return (result)
    return (aggregate(value ~ filename + line, result, sum))
}

runExperiment <- function ()
{
    requireArguments("mode", "output directory")
    mode <- match.arg(Arguments[1], c("instrument","report"))
    outDir <- expandFileName(Arguments[2])
    
    compiled <- getConfigVariable("CompiledCode", FALSE)
    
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
        
        # Compiled code is built unoptimised and instrumented for gcov, which
        # writes counts alongside the object files when each process exits
        if (compiled)
        {
            makevars <- file.path(outDir, "Makevars")
            writeLines(c(paste(c("CFLAGS","CXXFLAGS","CXX11FLAGS","CXX14FLAGS","CXX17FLAGS","CXX20FLAGS"), "+= -O0 --coverage"), "LDFLAGS += --coverage"), makevars)
            Sys.setenv(R_MAKEVARS_USER=makevars)
        }
        
        for (name in packages)
        {
            cat(paste0("Installing package \"", name, "\"... "))
            
            # Packages with compiled code are then built from a copy, to keep
            # instrumented objects and their counts out of the source tree
            path <- file.path(root, name)
            if (compiled && dir.exists(file.path(path,"src")))
            {
                dir.create(file.path(outDir,"src"), showWarnings=FALSE)
                file.copy(path, file.path(outDir,"src"), recursive=TRUE)
                path <- file.path(outDir, "src", name)
                unlink(list.files(file.path(path,"src"), "\\.(o|so|dll|gcno|gcda)$", full.names=TRUE))
            }
            
            # A failed installation only produces a warning, so promote it
            tryCatch(utils::install.packages(path, lib=lib, repos=NULL, type="source", quiet=TRUE, INSTALL_opts=c("--with-keep.source","--with-keep.parse.data","--no-multiarch")),
                warning=function(w) report(OL$Error, "Installation of package \"", name, "\" failed: ", conditionMessage(w)))
            
            # Discard counts from the post-installation load test
            if (compiled)
                unlink(list.files(file.path(path,"src"), "\\.gcda$", full.names=TRUE))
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
        # Package coverage, including packages that were never loaded. Any
        # built from copies are mapped back to their original source
        copies <- list.dirs(file.path(outDir,"src"), recursive=FALSE)
        paths <- if (length(copies) > 0) structure(file.path(root,basename(copies)), names=basename(copies))
        packageCoverage <- covr::trace_coverage(traceDir, lib=lib, paths=paths, relative_path=FALSE)
        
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
        lines <- rbind(lines[c("filename","line","value")], compiledCoverage(copies))
        lines$covered <- lines$value > 0
        lines$component <- ifelse(startsWith(lines$filename,"share/"), "experiments", sub("/.*$", "", lines$filename))
        lines$component <- ifelse(lines$filename %~% "^[^/]+/src/", paste(lines$component,"(compiled)"), lines$component)
        
        summarise <- function (groups)
        {
            result <- data.frame(lines=as.vector(table(groups)), covered=as.vector(tapply(lines$covered, groups, sum)), row.names=sort(unique(groups)))
            result$percent <- round(100 * result$covered / result$lines, 1)
            return (result)
        }
        
        byComponent <- summarise(lines$component)
        byFile <- summarise(lines$filename)
        byFile <- byFile[order(byFile$percent, rownames(byFile)),]
        
        # The tests set a narrow width, which would wrap the tables
        options(width=max(getOption("width"), 120L))
        summary <- rbind(byComponent, total=data.frame(lines=nrow(lines), covered=sum(lines$covered), percent=round(100*mean(lines$covered),1)))
        cat("Combined test coverage:\n\n")
        print(summary)
        
        sink(file.path(outDir, "coverage.txt"))
        print(byFile)
        sink()
        
        # An LCOV file, for editor plugins, genhtml and coverage services.
        # covr writes records for R code; any for compiled code are appended
        lcovFile <- file.path(outDir, "lcov.info")
        covr::lcov(counters, lcovFile)
        compiled <- lines[lines$filename %~% "^[^/]+/src/",]
        for (file in unique(compiled$filename))
        {
            x <- compiled[compiled$filename == file,]
            x <- x[order(x$line),]
            cat("TN:", paste0("SF:",file.path(root,file)), paste0("DA:",x$line,",",format(x$value,scientific=FALSE,trim=TRUE)), paste0("LF:",nrow(x)), paste0("LH:",sum(x$covered)), "end_of_record", "", sep="\n", file=lcovFile, append=TRUE)
        }
        
        # A badge, showing the coverage of R code only
        covr::badge(counters, file.path(outDir,"coverage.svg"))
        
        # A summary table for the run's page, if running in GitHub Actions
        stepSummary <- Sys.getenv("GITHUB_STEP_SUMMARY")
        if (stepSummary != "")
        {
            markdown <- c("## Test coverage", "", "| Component | Lines | Covered | Percent |", "|:--|--:|--:|--:|", paste0("| ", rownames(summary), " | ", summary$lines, " | ", summary$covered, " | ", summary$percent, "% |"), "")
            cat(markdown, sep="\n", file=stepSummary, append=TRUE)
        }
        
        cat(paste0("\nPer-file results written to ", file.path(outDir,"coverage.txt"), "\n"))
    }
}
