# Author: Robert Hijmans
# December 2026
# License GPL3

# Functions to make "tier 3" data by merging data from different datasets in the "tier 2" (compiled by group) data


get_tier2 <- function(path, group, dataset_id=NULL, related_to=NULL) {
	cpath <- file.path(path, "data", "compiled")
	fname <- function(type) file.path(cpath, paste0("carob_", group, "_latest", type, ".csv"))
	if (!file.exists(fname("_metadata"))) {
		stop("compiled (tier 2) data not found: ", fname("_metadata"), call.=FALSE)
	}
	idvars <- c("dataset_id", "record_id", "trial_id", "plot_id", "hhid", "sample_id")
	readf <- function(f, ids) {
		if (!file.exists(f)) return(NULL)
		# read as character to only guess the data types for the selected datasets
		x <- data.table::fread(f, colClasses="character", na.strings=c("", "NA"), data.table=FALSE, showProgress=FALSE)
		x <- .drop_all_na(x[x$dataset_id %in% ids, , drop=FALSE])
		if (nrow(x) == 0) return(NULL)
		x[x == ""] <- NA
		i <- !(names(x) %in% setdiff(idvars, "record_id"))
		x[i] <- lapply(x[i], utils::type.convert, as.is=TRUE)
		rownames(x) <- NULL
		x
	}

	meta <- utils::read.csv(fname("_metadata"))
	keep <- rep(TRUE, nrow(meta))
	if (!is.null(dataset_id)) {
		miss <- setdiff(dataset_id, meta$dataset_id)
		if (length(miss) > 0) {
			stop("not in the compiled ", group, " data: ", paste(miss, collapse=", "), call.=FALSE)
		}
		keep <- meta$dataset_id %in% dataset_id
	}
	if (!is.null(related_to)) {
		tags <- strsplit(as.character(meta$related_to), ";")
		keep <- keep & vapply(tags, function(i) any(trimws(i) %in% related_to), logical(1))
	}
	meta <- meta[keep, , drop=FALSE]
	if (nrow(meta) == 0) {
		stop("no datasets found in the compiled ", group, " data", call.=FALSE)
	}
	wide <- readf(fname(""), meta$dataset_id)
	none <- setdiff(meta$dataset_id, wide$dataset_id)
	if (length(none) > 0) {
		message("no records (perhaps dropped as duplicates) for: ", paste(none, collapse=", "))
	}
	rownames(meta) <- NULL
	list(meta=meta, wide=wide, long=readf(fname("_long"), meta$dataset_id))
}


get_related <- function(meta, role) {
	tags <- lapply(strsplit(as.character(meta$related_to), ";"), trimws)
	pat <- paste0("^", role, ":")
	tags <- lapply(tags, function(i) unique(sub(pat, "", grep(pat, i, value=TRUE))))
	data.frame(dataset_id=rep(meta$dataset_id, lengths(tags)), related_id=as.character(unlist(tags)))
}


# For each unique combination of dataset_id and "by" in x, find the matching rows in y
.enrich_match <- function(x, y, by, related, links) {
	as_id <- function(v) {
		v <- if (is.double(v)) ifelse(is.na(v), NA, sprintf("%.15g", v)) else as.character(v)
		v <- trimws(v)
		v[v %in% ""] <- NA
		v
	}
	get_ids <- function(d, vars, what) {
		miss <- setdiff(vars, names(d))
		if (length(miss) > 0) {
			stop("missing variable(s) in ", what, ": ", paste(miss, collapse=", "), call.=FALSE)
		}
		as.data.frame(lapply(d[vars], as_id))
	}
	make_key <- function(d) {
		k <- do.call(paste, c(unname(as.list(d)), sep="\r"))
		k[!stats::complete.cases(d)] <- NA
		k
	}

	xid <- get_ids(x, c("dataset_id", by), "x")
	yid <- get_ids(y, c("dataset_id", by), "y")
	xkey <- make_key(xid)
	i <- which(!duplicated(xkey) & !is.na(xkey))
	keys <- data.frame(key=xkey[i], xid[i, , drop=FALSE])

	related <- unique(get_ids(related, c("dataset_id", "related_id"), "related"))
	m <- merge(keys, related, by="dataset_id", sort=FALSE)
	target <- m[c("related_id", by)]

	if (!is.null(links)) {
		# ids that are written differently in y
		rby <- paste0("related_", by)
		links <- unique(get_ids(links, c("dataset_id", by, "related_id", rby), "links"))
		lfrom <- make_key(links[c("dataset_id", by, "related_id")])
		if (any(duplicated(lfrom))) {
			stop("links has more than one match for the same id: ", 
				paste(unique(links[[by[1]]][duplicated(lfrom)]), collapse=", "), call.=FALSE)
		}
		mkey <- make_key(m[c("dataset_id", by, "related_id")])
		if (any(!(lfrom %in% mkey))) {
			message("  ", sum(!(lfrom %in% mkey)), " row(s) in links are not used")
		}
		j <- match(mkey, lfrom)
		target[!is.na(j), by] <- links[j[!is.na(j)], rby]
	}

	rows <- split(seq_len(nrow(yid)), make_key(yid))
	rows <- rows[match(make_key(target), names(rows))]
	n <- lengths(rows)
	list(xkey=xkey, 
		pairs=data.frame(key=rep(m$key, n), row=as.integer(unlist(rows)), related_id=rep(m$related_id, n)))
}


# Add variables from y to x. The number of rows and the values in x do not change; only missing values are filled
enrich <- function(x, y, by, vars, related, links=NULL, fun=NULL, source=NULL, quiet=FALSE) {
	miss <- setdiff(vars, names(y))
	if (length(miss) > 0) {
		stop("missing variable(s) in y: ", paste(miss, collapse=", "), call.=FALSE)
	}
	if (any(vars %in% c("dataset_id", by))) {
		stop("vars cannot include dataset_id or the variables in 'by'", call.=FALSE)
	}
	m <- .enrich_match(x, y, by, related, links)
	keys <- unique(m$pairs$key)
	many <- unique(m$pairs$key[duplicated(m$pairs$key)])
	if ((length(many) > 0) && is.null(fun)) {
		stop("there are ", length(many), " ids that match several rows in y (such as ", 
			gsub("\r", " ", many[1]), "). Select rows in y or use argument 'fun'", call.=FALSE)
	}

	rows <- split(m$pairs$row, factor(m$pairs$key, levels=keys))
	first <- vapply(rows, function(i) i[1], integer(1))
	several <- which(lengths(rows) > 1)
	i <- match(m$xkey, keys)
	filled <- rep(FALSE, nrow(x))
	for (v in vars) {
		val <- y[[v]][first]
		if (is.numeric(val)) val <- as.numeric(val)
		differ <- 0
		for (j in several) {
			z <- y[[v]][rows[[j]]]
			z <- z[!is.na(z)]
			if (length(z) == 0) {
				val[j] <- NA
			} else if (is.numeric(z)) {
				val[j] <- fun(z)
			} else if (length(unique(z)) == 1) {
				val[j] <- z[1]
			} else {
				val[j] <- NA
				differ <- differ + 1
			}
		}
		if (differ > 0) {
			message("  ", v, ": not used for ", differ, " id(s) with several values that cannot be summarized")
		}
		val <- val[i]
		if (is.null(x[[v]])) x[[v]] <- rep(NA, nrow(x))
		fill <- is.na(x[[v]]) & !is.na(val)
		if (any(fill)) {
			x[[v]][fill] <- val[fill]
			filled <- filled | fill
		}
	}

	if (!is.null(source)) {
		src <- tapply(m$pairs$related_id, factor(m$pairs$key, levels=keys), function(s) paste(sort(unique(s)), collapse=";"))
		if (is.null(x[[source]])) x[[source]] <- rep(NA_character_, nrow(x))
		new <- as.character(src)[i[filled]]
		old <- x[[source]][filled]
		x[[source]][filled] <- ifelse(is.na(old) | (old == new), new, paste(old, new, sep=";"))
	}
	if (!quiet) {
		ids <- factor(x$dataset_id, levels=unique(x$dataset_id))
		n <- data.frame(dataset_id=levels(ids), records=as.vector(table(ids)), 
			matched=as.vector(tapply(!is.na(i), ids, sum)), filled=as.vector(tapply(filled, ids, sum)))
		message(paste(utils::capture.output(print(n, row.names=FALSE)), collapse="\n"))
	}
	x
}


# Get the rows of y that match x, with the dataset_id and "by" variables of x, to be used as long records
enrich_long <- function(x, y, by, vars, related, links=NULL, source=NULL) {
	miss <- setdiff(vars, names(y))
	if (length(miss) > 0) {
		stop("missing variable(s) in y: ", paste(miss, collapse=", "), call.=FALSE)
	}
	m <- .enrich_match(x, y, by, related, links)
	if (nrow(m$pairs) == 0) return(NULL)
	out <- x[match(m$pairs$key, m$xkey), c("dataset_id", by), drop=FALSE]
	vars <- setdiff(vars, names(out))
	out[vars] <- y[m$pairs$row, vars, drop=FALSE]
	if (!is.null(source)) out[[source]] <- m$pairs$related_id
	rownames(out) <- NULL
	out
}

