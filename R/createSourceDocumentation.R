#' Create source documentation for a given madrat full function or madrat package
#'
#' Collects the sources of all calc functions in the given full function or madrat package
#' and their respective bibtex entries in SOURCE_INFO.txt if available.
#' Saves a table with file names, their calc functions, sources and bibtex keys as csv.
#' Saves all bibtex entries in a .bib file.
#'
#' @author Leonie Schweiger, Tobias Diez, Falk Benke
#'
#' @param fullFunction a madrat full function
#' @param package a madrat package
#' @param outputFolder path to location to store output, defaults to current
#' working directory
#' @param fileName name of the files csv and bib file to be exported, defaults to "sources"
#' @param unresolvedCalcFunctions optional string vector of calc functions for which the sources should not be listed
#' when called by other calc functions. Instead, the calc functions will be listed explicitly under sources.
#' Useful for common calculations used as weight by many functions, e.g. GDP and Population.
#' Note that this implementation does not differentiate between sources read in by the excluded
#' calc functions and sources read in through another route.
#' So if function A calls functions B and C that each read in the same source D, but only
#' B is excluded, the source D is dropped, even though it is read in by function C.
#'
#' @export
createSourceDocumentation <- function(fullFunction = NULL, package = NULL, outputFolder = ".",
                                      fileName = "sources", unresolvedCalcFunctions = c()) {
  mapping <- extractCalcOutputCalls(fullFunction, package)

  # get mapping of calc functions to file names in full function
  mapping$Source <- ""
  mapping$BibTex <- ""

  bibtex <- list()

  # iterate over output files
  for (i in seq(1, nrow(mapping))) {
    fct <- mapping[i, "CalcFunction"]

    sources <- sort(madrat::getSources(fct)$source)

    # check if any of the excluded calc functions are called by this calc function
    for (u in unresolvedCalcFunctions) {
      if (u %in% madrat::getDependencies(fct, direction = "in")$func) {
        # remove sources associated with an excluded calc function and lists the
        # calc function explicitly in the "Source" column of the output
        sources <- c(setdiff(sources, sort(madrat::getSources(u)$source)), u)
      }
    }

    # add sources for a given output file
    mapping[i, "Source"] <- paste0(sources, collapse = ", ")

    bibentries <- c()

    # for each source, check if additional documentation in bibtex format is available
    for (s in sources) {
      sourceFile <- findSourceInfo(s)
      if (file.exists(sourceFile)) {
        b <- extractBibEntriesFromText(sourceFile)
        bibtex <- append(bibtex, b)
        bibentries <- append(bibentries, names(b))
      }
    }

    bibtexStr <- if (length(bibentries) == 0) "" else paste0("[@", sort(bibentries), "]", collapse = ", ")
    mapping[i, "BibTex"] <- bibtexStr
  }

  utils::write.csv(mapping, file.path(outputFolder, paste0(fileName, ".csv")), row.names = FALSE)
  if (length(bibtex) > 0) {
    writeLines(unique(unlist(bibtex, use.names = FALSE)), file.path(outputFolder, paste0(fileName, ".bib")))
  } else {
    message("No bibtex file was generated, because no bibtex documentation was found.")
  }
}

#' parse full function to obtain a mapping of calc functions and the output
#' files they are producing
#' @param fullFunction a madrat full function
#' @param package a madrat package name
extractCalcOutputCalls <- function(fullFunction = NULL, package = NULL) {
  if (!is.null(fullFunction)) {
    # convert the function body to text
    text <- paste(deparse(fullFunction), collapse = "\n")

    # regex to match calcOutput("FunctionName", ..., file = "filename.cs4r")
    pattern <- 'calcOutput\\s*\\(\\s*"([A-Za-z0-9_]+)"[^\\)]*file\\s*=\\s*"([A-Za-z0-9_./]+)"'

    # find matches
    matches <- gregexpr(pattern, text, perl = TRUE)
    captures <- regmatches(text, matches)[[1]]

    # extract filenames and function names
    extract <- lapply(captures, function(x) {
      m <- regmatches(x, regexec(pattern, x, perl = TRUE))[[1]]
      data.frame(Filename = m[3], CalcFunction = paste("calc", m[2], sep = ""), stringsAsFactors = FALSE)
    })

    # combine into one data.frame
    mapping <- do.call(rbind, extract)
    mapping <- mapping[order(mapping$Filename), , drop = FALSE]
    return(mapping)
  } else if (!is.null(package)) {
    # radix sorting is independent of the locale, which keeps the stored list stable across machines
    calcFunctions <- sort(grep("^calc", ls(getNamespace("mrindustry")), value = TRUE), method = "radix")
    return(data.frame(CalcFunction = calcFunctions))
  } else {
    stop("You must either pass 'fullFunction' or 'package'.")
  }
}


#' get the SOURCE_INFO.txt from the newest version of the source folder
#' @param source a madrat source name
findSourceInfo <- function(source) {
  sourceFolder <- madrat:::getSourceFolder(source, subtype = NULL) # nolint

  # Case 1 — SOURCE_INFO.txt directly in folder ----
  f <- file.path(sourceFolder, "SOURCE_INFO.txt")
  if (file.exists(f)) {
    return(f)
  }

  # Case 2 — versioned subfolders: v1, v1.0, v1.2.3, v10, etc. ----
  subdirs <- list.dirs(sourceFolder, full.names = TRUE, recursive = FALSE)
  basenames <- basename(subdirs)

  # Match folders that start with "v" followed by digits/dots
  # Examples allowed: v1, v2.0, v1.2.3, v2023.10.15
  versionDirs <- grep("^v[0-9]+(\\.[0-9]+)*$", basenames, value = TRUE)

  if (length(versionDirs) == 0) {
    return(NA_character_)
  }

  # Extract version numbers (remove leading "v") and pick the highest version
  parsedVersions <- numeric_version(sub("^v", "", versionDirs))
  bestVersion <- versionDirs[which(parsedVersions == max(parsedVersions))[1]]

  # Check for SOURCE_INFO.txt in that version folder
  f <- file.path(sourceFolder, bestVersion, "SOURCE_INFO.txt")

  if (file.exists(f)) {
    return(f)
  }

  # Nothing found
  return(NA_character_)
}


#' read a SOURCE_INFO.txt file and extract all bibtex entries while handling nested braces/parentheses
#' @param sourceFile a SOURCE_INFO.txt placed in a madrat source folder
extractBibEntriesFromText <- function(sourceFile) {
  text <- paste(readLines(sourceFile, warn = FALSE), collapse = "\n")

  chars <- unlist(strsplit(text, "", useBytes = TRUE))
  n <- length(chars)
  i <- 1
  entries <- character(0)

  while (i <= n) {
    if (chars[i] == "@") {
      start <- i
      # find next '{' or '(' after @
      j <- i + 1
      while (j <= n && !(chars[j] %in% c("{", "("))) j <- j + 1
      if (j > n) {
        i <- i + 1
        next
      }
      open_char <- chars[j]
      close_char <- if (open_char == "{") "}" else ")"
      depth <- 1
      k <- j + 1
      # walk forward tracking depth
      while (k <= n && depth > 0) {
        if (chars[k] == open_char) {
          depth <- depth + 1
        } else if (chars[k] == close_char) {
          depth <- depth - 1
        }
        k <- k + 1
      }
      if (depth == 0) {
        entry <- paste(chars[start:(k - 1)], collapse = "")
        entries <- c(entries, entry)
        i <- k
        next
      } else {
        # unmatched — skip this @ and continue
        i <- j + 1
        next
      }
    } else {
      i <- i + 1
    }
  }

  # get bibtex key from a vector of bibtex entries
  .getKey <- function(e) {
    m <- regexpr("@[a-zA-Z]+\\{([^,]+),", e, perl = TRUE)
    if (m == -1) {
      return(NA_character_)
    }
    key <- regmatches(e, m)
    sub("@[a-zA-Z]+\\{([^,]+),", "\\1", key, perl = TRUE)
  }

  names(entries) <- vapply(entries, .getKey, FUN.VALUE = "character")

  return(entries)
}
