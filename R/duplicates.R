# Author: Robert Hijmans
# December 2026
# License GPL3

# Duplicates between datasets are identified with variables that hold one or more dataset_ids (separated by ";")
#   duplicate_of: this is a copy; the preferred copy is in the dataset(s) listed
#   duplicate_in: this is the preferred copy; there is another copy in the dataset(s) listed
# and with a logical variable
#   duplicate_keep: TRUE for a copy (duplicate_of) that should not be dropped, to keep an experiment complete


# datasets with a finished script (that is, not in _todo, _rejected, _duplicates, etc.); lower case
.carob_finished_ids <- function(path) {
	ff <- list.files(file.path(path, "scripts"), pattern="\\.R$", recursive=TRUE, full.names=TRUE)
	ff <- ff[!grepl(.carob_skip_script_re, ff)]
	tolower(gsub("\\.R$", "", basename(ff)))
}


# one row for each record and dataset_id in "field"
.duplicate_marks <- function(x, field) {
	if (is.null(x[[field]])) {
		return(data.frame(row=integer(0), id=character(0), other=character(0)))
	}
	ids <- lapply(strsplit(as.character(x[[field]]), ";"), function(i) {
		i <- trimws(i)
		unique(i[!is.na(i) & nzchar(i)])
	})
	row <- rep(seq_along(ids), lengths(ids))
	data.frame(row=row, id=as.character(x$dataset_id[row]), other=as.character(unlist(ids)))
}


# Get the marked records in the tier 1 data (data/clean) of all groups, and find out which datasets are available
.get_duplicates_info <- function(path) {
	finished <- .carob_finished_ids(path)
	cpath <- file.path(path, "data", "clean")
	ff <- list.files(cpath, pattern="\\.csv$", recursive=TRUE)
	ff <- ff[!grepl("(_meta_variable|_meta|_long|_wth|_nodata)\\.csv$", ff)]
	ids <- tolower(gsub("\\.csv$", "", basename(ff)))
	ff <- ff[ids %in% finished]
	ids <- ids[ids %in% finished]

	vars <- c("dataset_id", "record_id", "yield", "duplicate_of", "duplicate_in", "duplicate_keep")
	marks <- lapply(ff, function(f) {
		fname <- file.path(cpath, f)
		h <- readLines(fname, n=1, warn=FALSE)
		if (!any(grepl("duplicate_(of|in)", h))) return(NULL)
		nms <- gsub("\"", "", strsplit(h, ",")[[1]])
		d <- data.table::fread(fname, select=vars[vars %in% nms], colClasses="character", na.strings=c("", "NA"), data.table=FALSE, showProgress=FALSE)
		for (v in setdiff(vars, names(d))) d[[v]] <- rep(NA, nrow(d))
		nrec <- nrow(d)
		d$duplicate_of[d$duplicate_of == ""] <- NA
		d$duplicate_in[d$duplicate_in == ""] <- NA
		d <- d[!(is.na(d$duplicate_of) & is.na(d$duplicate_in)), c(vars)]
		d$group <- rep(dirname(f), nrow(d))
		d$nrec <- rep(nrec, nrow(d))
		d
	})
	marks <- do.call(rbind, marks)
	info <- list(finished=finished, marks=marks, available=character(0), cc=character(0))
	if (is.null(marks) || (nrow(marks) == 0)) return(info)

	info$of <- .duplicate_marks(marks, "duplicate_of")
	info$din <- .duplicate_marks(marks, "duplicate_in")

	# datasets with a preferred copy that have records
	i <- which(ids %in% tolower(info$of$other))
	i <- i[vapply(file.path(cpath, ff[i]), function(f) length(readLines(f, n=2, warn=FALSE)) == 2, logical(1))]
	info$available <- unique(ids[i])

	i <- which(ids %in% c(info$available, tolower(info$of$id)))
	cc <- vapply(file.path(cpath, gsub("\\.csv$", "_meta.csv", ff[i])), function(f) {
		file.exists(f) && any(grepl("CC|ETALAB", utils::read.csv(f)$license))
	}, logical(1))
	info$cc <- unique(ids[i][cc])
	info
}


# Which records can be dropped because the preferred copy is available (in any group)?
# With cc=TRUE the preferred copy must also have a CC license
.find_duplicates_to_drop <- function(x, info, cc=FALSE, quiet=FALSE) {
	drop <- rep(FALSE, nrow(x))
	of <- .duplicate_marks(x, "duplicate_of")
	if (nrow(of) == 0) return(drop)

	id <- tolower(of$id)
	other <- tolower(of$other)
	available <- info$available
	if (cc) available <- intersect(available, info$cc)

	# if two datasets refer to each other with duplicate_of, both copies would be lost.
	# only accept that if the other dataset has preferred copies (duplicate_in) as well
	conflict <- (paste(other, id) %in% tolower(paste(info$of$id, info$of$other))) &
		!(paste(id, other) %in% tolower(paste(info$din$other, info$din$id)))
	conflict <- conflict | (id == other)

	# copies that are kept on purpose; may be logical or character 
	keep <- rep(FALSE, nrow(of))
	if (!is.null(x$duplicate_keep)) {
		keep <- toupper(trimws(as.character(x$duplicate_keep[of$row]))) %in% c("TRUE", "T", "1")
	}

	ok <- (other %in% available) & !conflict & !keep
	drop[of$row[ok]] <- TRUE

	if (!quiet) {
		of$why <- "no tier 1 data"
		of$why[!(other %in% info$finished)] <- "not a finished dataset"
		of$why[conflict] <- "both datasets use duplicate_of for each other"
		of$why[keep] <- "on purpose, duplicate_keep is TRUE"
		of$why[ok] <- ""
		# a record is only kept if none of the other datasets is available
		of <- of[ok | !drop[of$row], ]
		n <- stats::aggregate(list(n=of$row), of[c("id", "other", "why")], length)
		txt <- ifelse(n$why == "",
			paste0("  dropped ", n$n, " record(s) of ", n$id, " that are also in ", n$other),
			paste0("  kept ", n$n, " record(s) of ", n$id, " that are also in ", n$other, " (", n$why, ")"))
		message(paste(txt, collapse="\n"))
	}
	drop
}


# Are the duplicates in a compiled file still what they should be? That may not be the case if 
# a dataset with the preferred copy (perhaps in another group) has become available, or is no longer available
.duplicates_up_to_date <- function(f, grp, info, cc=FALSE) {
	x <- info$marks[info$marks$group == grp & !is.na(info$marks$duplicate_of), ]
	if (cc) x <- x[tolower(x$dataset_id) %in% info$cc, ]
	if (is.null(x) || (nrow(x) == 0)) return(TRUE)
	if (!file.exists(f)) return(FALSE)
	x <- x[!.find_duplicates_to_drop(x, info, cc=cc, quiet=TRUE), ]
	
	vars <- c("dataset_id", "record_id", "duplicate_of")
	nms <- names(data.table::fread(f, nrows=0))
	have <- character(0)
	if (all(vars %in% nms)) {
		y <- data.table::fread(f, select=vars, colClasses="character", na.strings=c("", "NA"), data.table=FALSE, showProgress=FALSE)
		y <- y[!is.na(y$duplicate_of) & (y$duplicate_of != "") & (tolower(y$dataset_id) %in% info$finished), ]
		have <- paste(y$dataset_id, y$record_id)
	}
	setequal(have, paste(x$dataset_id, x$record_id))
}


# Which long records belong to wide records that are dropped? 
# Long records can be linked by record_id, or by hhid, plot_id and/or trial_id
# They are only dropped if all the wide records they are linked to are dropped
.find_long_to_drop <- function(long, wide, drop) {
	out <- rep(FALSE, nrow(long))
	vars <- c("record_id", "hhid", "plot_id", "trial_id")
	vars <- vars[vars %in% names(long) & vars %in% names(wide)]

	# avoid that 100000 becomes "1e+05" in only one of the two tables
	as_id <- function(x) {
		out <- if (is.double(x)) sprintf("%.15g", x) else as.character(x)
		out[is.na(x)] <- ""
		out
	}

	for (id in unique(wide$dataset_id[drop])) {
		i <- which(long$dataset_id %in% id)
		w <- which(wide$dataset_id %in% id)
		if (length(i) == 0) next
		lid <- lapply(vars, function(v) as_id(long[[v]][i]))
		wid <- lapply(vars, function(v) as_id(wide[[v]][w]))
		names(lid) <- names(wid) <- vars
		# only use the variables that this dataset has in the wide records
		v <- vars[vapply(wid, function(x) any(x != ""), logical(1))]
		if (length(v) == 0) next

		has <- vapply(lid[v], function(x) x != "", logical(length(i)))
		has <- matrix(has, ncol=length(v), dimnames=list(NULL, v))
		if ("record_id" %in% v) {
			has[has[, "record_id"], v != "record_id"] <- FALSE
		}
		# the variables that have a value can differ between long records
		pattern <- apply(has, 1, function(h) paste(v[h], collapse=" "))
		for (p in setdiff(unique(pattern), "")) {
			k <- strsplit(p, " ")[[1]]
			j <- pattern == p
			klong <- do.call(paste, c(unname(lapply(lid[k], function(x) x[j])), sep="\r"))
			kwide <- do.call(paste, c(unname(wid[k]), sep="\r"))
			d <- drop[w]
			out[i[j]] <- (klong %in% kwide[d]) & !(klong %in% kwide[!d])
		}
	}
	out
}


.drop_duplicates <- function(wide, long, info, cc=FALSE, quiet=FALSE) {
	drop <- .find_duplicates_to_drop(wide, info, cc=cc, quiet=quiet)
	if (any(drop)) {
		if (!is.null(long) && (nrow(long) > 0)) {
			long <- .drop_all_na(long[!.find_long_to_drop(long, wide, drop), , drop=FALSE])
		}
		wide <- .drop_all_na(wide[!drop, , drop=FALSE])
	}
	list(wide=wide, long=long)
}


# Are there datasets of which all records are dropped? The script of such a dataset can be moved to _duplicates
.check_full_duplicates <- function(path, groups, info) {
	x <- info$marks
	x <- x[(x$group %in% groups) & !is.na(x$duplicate_of), ]
	if (is.null(x) || (nrow(x) == 0)) return(invisible(NULL))
	x <- x[.find_duplicates_to_drop(x, info, quiet=TRUE), ]
	
	get_names <- function(id, type) {
		f <- list.files(file.path(path, "data", "clean"), pattern=paste0("^", gsub(".", "\\.", id, fixed=TRUE), type, "\\.csv$"), 
			recursive=TRUE, full.names=TRUE, ignore.case=TRUE)
		unlist(lapply(f, function(i) names(data.table::fread(i, nrows=0))))
	}

	msg <- NULL
	for (d in split(x, paste(x$group, x$dataset_id))) {
		if (nrow(d) < d$nrec[1]) next
		id <- d$dataset_id[1]
		other <- unique(.duplicate_marks(d, "duplicate_of")$other)
		other <- other[tolower(other) %in% info$available]
		txt <- paste0("  ", id, " (", d$group[1], "): all ", nrow(d), " record(s) are also in ", 
			paste(other, collapse=", "), ". The script can be moved to _duplicates")
		
		long <- get_names(id, "_long")
		if (length(long) > 0) {
			have <- unlist(lapply(other, function(i) c(get_names(i, ""), get_names(i, "_long"))))
			miss <- setdiff(long, c(have, "record_id", "trial_id", "plot_id", "hhid"))
			txt <- c(txt, paste0("    but check the long data", if (length(miss) > 0) 
				paste0("; variables not in the other dataset(s): ", paste(miss, collapse=", "))))
		}
		# datasets that refer to this one for their preferred copy
		ref <- unique(info$of$id[tolower(info$of$other) == tolower(id)])
		if (length(ref) > 0) {
			txt <- c(txt, paste0("    but first change duplicate_of in ", paste(ref, collapse=", ")))
		}
		msg <- c(msg, txt)
	}
	if (!is.null(msg)) {
		message(paste(c("datasets that are full duplicates:", msg), collapse="\n"))
	}
	invisible(msg)
}


# Are duplicates marked in both datasets, and are the number of records and their yields the same?
# Only messages, as there can be good reasons for a difference (e.g. plot data and treatment means)
.check_duplicate_marks <- function(path, groups, info) {
	x <- info$marks
	if (is.null(x) || (nrow(x) == 0)) return(invisible(NULL))
	finished <- info$finished
	of <- info$of
	din <- info$din
	ofkey <- tolower(paste(of$id, of$other))
	inkey <- tolower(paste(din$other, din$id))
	pairs <- data.frame(
		copy = c(of$id, din$other), 
		preferred = c(of$other, din$id), 
		group = x$group[c(of$row, din$row)],
		key = c(ofkey, inkey)
	)
	pairs <- pairs[pairs$key %in% pairs$key[pairs$group %in% groups], ]
	pairs <- pairs[!duplicated(pairs$key), ]

	scripts <- list.files(file.path(path, "scripts"), pattern="\\.R$", recursive=TRUE)
	scripts <- tolower(gsub("\\.R$", "", basename(scripts)))

	msg <- NULL
	for (i in seq_len(nrow(pairs))) {
		p <- pairs[i, ]
		ids <- c(p$copy, p$preferred)
		txt <- NULL
		noscript <- !(tolower(ids) %in% scripts)
		if (any(noscript)) {
			txt <- paste("there is no script for", ids[noscript])
		} else if (tolower(p$copy) == tolower(p$preferred)) {
			txt <- "a dataset cannot be a duplicate of itself"
		} else if (all(tolower(ids) %in% finished)) {
			a <- of$row[ofkey == p$key]
			b <- din$row[inkey == p$key]
			if (length(b) == 0) {
				txt <- paste0(length(a), " record(s) with duplicate_of, but duplicate_in is not used in ", p$preferred)
			} else if (length(a) == 0) {
				txt <- paste0(length(b), " record(s) with duplicate_in, but duplicate_of is not used in ", p$copy)
			} else if (length(a) != length(b)) {
				txt <- paste0(length(a), " record(s) with duplicate_of, but ", length(b), " with duplicate_in")
			} else {
				ya <- sort(as.numeric(x$yield[a]))
				yb <- sort(as.numeric(x$yield[b]))
				if (length(ya) != length(yb)) {
					txt <- paste0("number of records with yield is different (", length(ya), " and ", length(yb), ")")
				} else {
					# allow for rounding
					n <- sum(abs(ya - yb) > pmax(1, 0.005 * abs(yb)))
					if (n > 0) txt <- paste0("yield is different for ", n, " of ", length(ya), " records")
				}
			}
		}
		if (!is.null(txt)) {
			msg <- c(msg, paste0("  ", p$copy, " (copy) and ", p$preferred, " (preferred): ", txt))
		}
	}
	if (!is.null(msg)) {
		message(paste(c("duplicates between datasets that are not in sync:", msg), collapse="\n"))
	}
	invisible(msg)
}

