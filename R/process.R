# Author: Robert Hijmans
# May 2021
# License GPL3


get_function <- function(name, path, group="") {
	f <- file.path(path, "scripts", group, "_functions.R")
	source(f, local=TRUE)
	get(name)
}


.functions_mtimes <- function(path) {
	base <- file.path(path, "scripts")
	ff <- list.files(base, pattern="^_functions\\.R$", full.names=TRUE, recursive=TRUE)
	ff <- ff[!grepl(.carob_skip_script_re, ff)]
	if (length(ff) == 0) {
		return(structure(as.POSIXct(character(0)), names=character(0)))
	}
	dirs <- normalizePath(dirname(ff), winslash="/", mustWork=FALSE)
	bdir <- normalizePath(base, winslash="/", mustWork=FALSE)
	grps <- ifelse(dirs == bdir, "", substr(dirs, nchar(bdir) + 2L, nchar(dirs)))
	mtimes <- file.mtime(ff)
	names(mtimes) <- grps
	mtimes
}


.script_function_groups <- function(f, script_group, stale_groups=NULL) {
	txt <- tryCatch(readLines(f, warn=FALSE), error=function(e) character(0))
	if (!any(grepl("get_function\\s*\\(", txt))) {
		return(character(0))
	}
	if (!is.null(stale_groups) && !(script_group %in% stale_groups) && !("" %in% stale_groups)) {
		pat <- paste0("[\"'](", paste(stale_groups, collapse="|"), ")[\"']")
		if (!any(grepl(pat, txt))) {
			return(character(0))
		}
	}
	parsed <- tryCatch(parse(text=txt, keep.source=FALSE), error=function(e) NULL)
	if (is.null(parsed)) {
		return(script_group)
	}
	groups <- character(0)
	walk <- function(expr) {
		if (!is.call(expr) && !is.expression(expr)) return()
		if (is.call(expr)) {
			fn <- expr[[1]]
			is_gf <- identical(fn, as.name("get_function")) ||
				(is.call(fn) &&
				 (identical(fn[[1]], as.name("::")) || identical(fn[[1]], as.name(":::"))) &&
				 identical(fn[[2]], as.name("carobiner")) &&
				 identical(fn[[3]], as.name("get_function")))
			if (is_gf) {
				mc <- tryCatch(match.call(get_function, expr), error=function(e) NULL)
				if (!is.null(mc)) {
					grp <- mc$group
					if (is.null(grp)) {
						groups <<- c(groups, "")
					} else if (is.character(grp) && length(grp) == 1) {
						groups <<- c(groups, grp)
					} else {
						groups <<- c(groups, script_group)
					}
				}
			}
		}
		for (i in seq_along(expr)) {
			walk(expr[[i]])
		}
	}
	walk(parsed)
	unique(groups)
}


.functions_updated <- function(have, path) {
	n <- nrow(have)
	out <- rep(FALSE, n)
	if (n == 0) return(out)
	fm <- .functions_mtimes(path)
	if (length(fm) == 0) return(out)
	max_fm <- max(fm, na.rm=TRUE)
	cand <- which(!is.na(have$data) & !is.na(have$csvtime) & !is.na(have$Rtime) &
		(have$Rtime <= have$csvtime) & (have$csvtime < max_fm))
	for (i in cand) {
		stale_groups <- names(fm)[!is.na(fm) & (fm > have$csvtime[i])]
		grps <- .script_function_groups(have$Rfile[i], have$group[i], stale_groups=stale_groups)
		if (length(grps) == 0) next
		if (any(grps %in% stale_groups)) {
			out[i] <- TRUE
		}
	}
	out
}


.drop_all_na <- function(x) {
	if (is.null(x) || !is.data.frame(x) || nrow(x) == 0) return(x)
	keep <- vapply(x, function(col) {
		if (is.character(col)) any(!is.na(col) & nzchar(trimws(col))) else any(!is.na(col))
	}, logical(1))
	x[, keep, drop=FALSE]
}


sort_by_terms <- function(x, type, group, keep_extra=FALSE) {
	if (is.null(x)) return(x)
	if (type == "metadata") {
		trms <- get_metadata_terms()$name
		trms <- c(trms, "crops", "countries")
	} else if (type == "weather") {
		# Match check_weather(): keep general/location/soil terms (date, time, geo, soil_temp, etc.)
		trms <- vocal::accepted_variables(c("general", "location", "weather", "soil"))$name
	} else {
		#vars <- get_groupvars(group)
		#trms <- vocal::accepted_variables(vars)
		trms <- vocal::accepted_variables()$name
		# needed to drop duplicates, also if the vocabulary does not have these yet
		trms <- c(trms, "duplicate_of", "duplicate_in", "duplicate_keep")
	}
	known <- unique(trms[trms %in% names(x)])
	if (keep_extra) {
		# extra variables are kept in individual clean files and dropped at compile
		extra <- setdiff(names(x), known)
		x[, c(known, extra), drop=FALSE]
	} else {
		x[, known, drop=FALSE]
	}
}


zip_clean <- function(path) {

	pzip <- Sys.getenv("R_ZIPCMD")
	if (pzip == "") {pzip <- "zip"}
	zipflags <- "-jq9"		

	zpath <- file.path(path, "data", "clean", "zip")
	dir.create(zpath, FALSE, FALSE)

	ff <- list.files(file.path(path, "data", "clean"), pattern="_meta.csv$", recursive=TRUE, full.names=TRUE)
	zz <- file.path(zpath, basename(gsub("_meta.csv", ".zip", ff)))
	
	e <- file.exists(zz)
	if (sum(e) > 0) {
		i <- which(e)
		zzi <- zz[i]
		ffinfo <- file.info(ff[i])$mtime
		zzinfo <- file.info(zzi)$mtime
		j <- zzinfo < ffinfo
		if (any(j)) {
			rz <- zzi[j]
			file.remove(rz)
		}
	}

	j <- !file.exists(zz)
    nf <- ff[j]	
    nz <- zz[j] 
	for (i in 1:length(nf)) {
		d <- utils::read.csv(nf[i])
		if (grepl("CC|ETALAB|not specified", d$license)) {
			pat <- paste0(gsub("_meta.csv", "", basename(nf[i])), ".*.csv")
			fd <- list.files(dirname(nf[i]), pattern=pat, full.names=TRUE, recursive=TRUE)
			utils::zip(nz[i], fd, zipflags, zip=pzip)
		}
	}
}


## compilations are versioned by "yearmonth" for each month in which the file changed
make_version <- function(path) {
	cpath <- file.path(path, "data", "compiled")
	ff <- list.files(cpath, pattern="latest", full.names=TRUE)
	fmonth <- gsub("-", "", substr(file.info(ff)$mtime, 1, 7))
	thismonth <- gsub("-", "", substr(Sys.time(), 1, 7))
	i <- thismonth > fmonth
	if (any(i)) {
		ff <- ff[i]
		fm <- fmonth[i]
		d <- cbind(fm, ff)
		vf <- apply(d, 1, \(x) gsub("_latest", paste0("_", x[1]), x[2]))
		j <- !file.exists(vf)
		if (any(j)) {
			ff <- ff[j]
			vf <- vf[j]
			file.rename(ff, vf)
		}
	}
}

combine_compiled <- function(path, ...) {

	cpath <- file.path(path, "data", "compiled")

	pzip <- Sys.getenv("R_ZIPCMD")
	if (pzip == "") {pzip <- "zip"}
	zipflags <- "-jq9"

	old <- list.files(cpath, pattern = "^carob_all_latest.*\\.(csv|zip)$", full.names=TRUE)
	if (length(old) > 0) file.remove(old)

	ff <- list.files(cpath, pattern = "^carob_.*_latest.*\\.csv$", full.names=TRUE)
	ff <- ff[!grepl("^carob_all_", basename(ff))]

	ti <- grep("_latest_terms\\.csv$", ff)
	fterms <- NULL
	if (length(ti) > 0) {
		tf <- ff[ti]
		ff <- ff[-ti]
		newest <- tf[which.max(file.info(tf)$mtime)]
		fterms <- file.path(tempdir(), "carob_terms.csv")
		file.copy(newest, fterms, overwrite=TRUE)
		on.exit(unlink(fterms), add=TRUE)
	}

	mf <- grep("_latest_metadata\\.csv$", ff, value=TRUE)
	if (length(mf) > 0) {
		meta <- do.call(bindr, lapply(mf, utils::read.csv))
		fmeta <- file.path(cpath, "carob_all_metadata.csv")
		data.table::fwrite(meta, fmeta, row.names=FALSE)
	}

	out <- character(0)
	for (add in c("-cc", "")) {
		is_cc <- grepl("-cc\\.csv$", ff)
		fi <- if (add == "-cc") ff[is_cc] else ff[!is_cc]
		if (length(fi) == 0) next
		fzip <- file.path(cpath, paste0("carob_all_latest", add, ".zip"))
		if (file.exists(fzip)) file.remove(fzip)
		zf <- c(fi, fterms)
		utils::zip(fzip, zf, flags=zipflags, zip=pzip)
		out <- c(out, fzip)
	}
	invisible(out)
}


compile_carob <- function(path, group="", split_license=FALSE, zip=FALSE, excel=FALSE, cache=TRUE) {

	make_version(path)

	warn <- options("warn")
	if (warn$warn < 1) {
		on.exit(options(warn=warn$warn))
		options(warn=1)
	}
	dir.create(file.path(path, "data", "compiled"), showWarnings = FALSE, recursive = TRUE)
	fff <- list.files(file.path(path, "data", "clean", group), pattern=".csv$", recursive=TRUE)

	vocal::set_vocabulary(carob_vocabulary(), quiet=TRUE)
	#vocal::check_vocabulary(quiet=TRUE)

	if (group == "") {
		grps <- unique(sapply(strsplit(fff, "/"), function(i) ifelse(length(i) > 1, i[1], "doi")))
		grps <- grps[grps != "draft"]
	} else {
		fff <- file.path(group, fff)
		grps <- group
	}
		
	ret <- NULL
	if (zip) {
		pzip <- Sys.getenv("R_ZIPCMD")
		if (pzip == "") {
			pzip <- "zip"
		}
		zipflags <- "-jq9"		
	}
	
	fgrp <- dirname(fff)
	dupinfo <- .get_duplicates_info(path)
	compiled <- NULL

	for (grp in grps) {

		wgroup <- ifelse(grp == "doi", "", paste0("_", grp, "_latest"))

		ff <- file.path(path, "data", "clean", fff[fgrp == grp])
		outft <- file.path(path, "data", "compiled", paste0("carob", wgroup, "_terms.csv"))
		if (file.exists(outft) && cache) {
			ft <- file.info(outft)$mtime
			fftime <- file.info(ff)$mtime
			if (all(fftime < ft)) {
				# also recompile if the availability of the preferred copy of a duplicate has changed
				fcomp <- file.path(path, "data", "compiled", paste0("carob", wgroup, c(".csv", "-cc.csv")))
				if (.duplicates_up_to_date(fcomp[1], grp, dupinfo) && 
					(!split_license || .duplicates_up_to_date(fcomp[2], grp, dupinfo, cc=TRUE))) next
			}
		}

		print(grp)
		compiled <- c(compiled, grp)

		mi <- grepl("_meta\\.csv$", ff)
		li <- grepl("_long\\.csv$", ff)
		wi <- grepl("_wth\\.csv$", ff)
		vi <- grepl("_meta_variable\\.csv$", ff)
		# drop variables that are not in the vocabulary (kept in individual clean files)
		x <- sort_by_terms(.binder(ff[mi]), "metadata", grp)
		x[is.na(x)] <- ""
		x[] <- sapply(x, function(i) gsub("\n", " ", i))
		x[] <- sapply(x, function(i) gsub("\t", " ", i))
		y <- .drop_all_na(sort_by_terms(.binder(ff[!(mi | li | wi | vi)]), "records", grp))
# should be dealt with in source file
#		if ("reference" %in% colnames(y)) {
#			y$reference <- gsub("\n", " ", y$reference)
#			y$reference <- gsub("\t", " ", y$reference)
#		}
		z <- if (any(li)) .drop_all_na(sort_by_terms(.binder(ff[li]), "records", grp)) else NULL
		w <- if (any(wi)) .drop_all_na(sort_by_terms(.binder(ff[wi]), "weather", grp)) else NULL
		v <- if (any(vi)) .drop_all_na(sort_by_terms(.binder(ff[vi]), "soil", grp, keep_extra=TRUE)) else NULL
		
		wf <- list.files(file.path(path, "data", "messages", grp), full.names=TRUE)
		if (length(wf) > 0) {
			wrn <- .binder(wf)
			have_warnings <- TRUE
		} else {
			have_warnings <- FALSE
		}
		
		#gvars <- get_groupvars(grp)
		#
		gterms <- vocal::accepted_variables()[, c("name", "type", "unit", "description")]
		cm <- get_carob_metadata_terms()
		if (!is.null(cm) && nrow(cm) > 0) {
			cm <- cm[!(cm$name %in% gterms$name), c("name", "type", "unit", "description"), drop=FALSE]
			gterms <- rbind(gterms, cm)
		}

#		utils::write.csv(gterms, outft, row.names=FALSE)
		data.table::fwrite(gterms, outft, row.names=FALSE)
		if (split_license) {
			xx <- x[grepl("CC|ETALAB", x[,"license"]), ]
			# the preferred copy of a duplicate must also have a CC license
			dd <- .drop_duplicates(y[y$dataset_id %in% xx[, "dataset_id"], ], z[z$dataset_id %in% xx[, "dataset_id"], ], dupinfo, cc=TRUE, quiet=TRUE)
			yy <- .drop_all_na(dd$wide)
			zz <- .drop_all_na(dd$long)

			if (have_warnings) wwrn <- wrn[wrn$dataset_id %in% xx[, "dataset_id"], ]
			if (nrow(xx) > 0) {
				outmf <- file.path(path, "data", "compiled", paste0("carob", wgroup, "_metadata-cc.csv"))
				#utils::write.csv(xx, outmf, row.names=FALSE)
				data.table::fwrite(xx, outmf, row.names=FALSE)
				outff <- file.path(path, "data", "compiled", paste0("carob", wgroup, "-cc.csv"))
				data.table::fwrite(yy, outff, row.names=FALSE)
				if (have_warnings) {
					outwf <- file.path(path, "data", "compiled", paste0("carob", wgroup, "_warnings-cc.csv"))
					data.table::fwrite(wwrn, outwf, row.names=FALSE)
				} else {
					outwf <- NULL
				}
				
				outlf <- file.path(path, "data", "compiled", paste0("carob", wgroup, "_long-cc.csv"))
				if (!is.null(zz) && nrow(zz) > 0) {
					data.table::fwrite(zz, outlf, row.names=FALSE)
				} else {
					if (file.exists(outlf)) file.remove(outlf)
					outlf <- NULL
				}
				outwthf <- NULL
				if (!is.null(w) && nrow(w) > 0) {
					ww <- .drop_all_na(w[w$dataset_id %in% xx[, "dataset_id"], ])
					if (nrow(ww) > 0) {
						outwthf <- file.path(path, "data", "compiled", paste0("carob", wgroup, "_wth-cc.csv"))
						data.table::fwrite(ww, outwthf, row.names=FALSE)
					}
				}
				outvf <- NULL
				if (!is.null(v) && nrow(v) > 0) {
					vv <- .drop_all_na(v[v$dataset_id %in% xx[, "dataset_id"], ])
					if (nrow(vv) > 0) {
						outvf <- file.path(path, "data", "compiled", paste0("carob", wgroup, "_meta_variable-cc.csv"))
						data.table::fwrite(vv, outvf, row.names=FALSE)
					}
				}
				if (zip) {
					fzip <- gsub(".csv$", ".zip", outff)
					if (file.exists(fzip)) file.remove(fzip)
					utils::zip(fzip, c(outft, outmf, outff, outlf, outwthf, outvf, outwf), zipflags, zip=pzip)
				} 
				if (excel && (nrow(yy) < 1e6)) {
					fxls <- gsub(".csv$", ".xlsx", outff)
					if (have_warnings) {
						dx <- list(sources=xx, terms=gterms, data=yy, warnings=wwrn)
					} else {
						dx <- list(sources=xx, terms=gterms, data=yy) # warnings=NULL)?
					}
					writexl::write_xlsx(dx, fxls)
				}
			}
		}
		dd <- .drop_duplicates(y, z, dupinfo)
		y <- dd$wide
		z <- dd$long
		if (have_warnings) {
			outwf <- file.path(path, "data", "compiled", paste0("carob", wgroup, "_warnings.csv"))
			data.table::fwrite(wrn, outwf, row.names=FALSE)
		} else {
			outwf <- NULL
		}
		outmf <- file.path(path, "data", "compiled", paste0("carob", wgroup, "_metadata.csv"))
		data.table::fwrite(x, outmf, row.names=FALSE)
		outff <- file.path(path, "data", "compiled", paste0("carob", wgroup, ".csv"))
		data.table::fwrite(y, outff, row.names=FALSE)
		outlf <- file.path(path, "data", "compiled", paste0("carob", wgroup, "_long.csv"))
		if (!is.null(z) && nrow(z) > 0) {
			data.table::fwrite(z, outlf, row.names=FALSE)
		} else {
			if (file.exists(outlf)) file.remove(outlf)
			outlf <- NULL
		}
		if (!is.null(w) && nrow(w) > 0) {
			outwthf <- file.path(path, "data", "compiled", paste0("carob", wgroup, "_wth.csv"))
			data.table::fwrite(w, outwthf, row.names=FALSE)
		} else {
			outwthf <- NULL
		}
		if (!is.null(v) && nrow(v) > 0) {
			outvf <- file.path(path, "data", "compiled", paste0("carob", wgroup, "_meta_variable.csv"))
			data.table::fwrite(v, outvf, row.names=FALSE)
		} else {
			outvf <- NULL
		}
		if (zip) {
			fzip <- gsub(".csv$", ".zip", outff)
			if (file.exists(fzip)) file.remove(fzip)
			utils::zip(fzip, c(outft, outmf, outff, outlf, outwthf, outvf, outwf), flags=zipflags, zip=pzip)
		}
		if (excel && (nrow(y) < 1e6)) {
			fxls <- gsub(".csv$", ".xlsx", outff)
			dx <- list(sources=x, terms=gterms, data=y, warnings=wrn)
			writexl::write_xlsx(dx, fxls)
		}
		
		ret <- c(ret, outmf, outff)
		utils::flush.console()
	}
	if (!is.null(compiled)) {
		.check_duplicate_marks(path, compiled, dupinfo)
	}
	.check_full_duplicates(path, grps, dupinfo)
	ret
}


run_carob <- function(cleanuri, path, group="", quiet=FALSE) {
	w <- options("warn")
	if (w$warn < 1) {
		on.exit(options(warn=w$warn))
		options(warn=1)
	}

	ff <- list.files(file.path(path, "scripts", group), pattern="R$", full.names=TRUE, recursive=TRUE)
	f <- grep(cleanuri, ff, value=TRUE)
	carob_script <- function() {FALSE}
	rm(carob_script)
	if (!quiet) cat(basename(f), "\n"); utils::flush.console()
	source(f, local=TRUE)
	if (!exists("carob_script")) {
		stop(" ", basename(f), " does not have a 'carob_script' function", call.=FALSE)
	}
	ok <- tryCatch(
		carob_script(path),
		carob_version_updated = function(e) {
			message("  ", conditionMessage(e), " (retrying)")
			utils::flush.console()
			carob_script(path)
		}
	)
	if (!ok) {
		cat(paste(" ", basename(f), " failed\n"))
	}
	invisible(TRUE)
}



process_carob <- function(path, group="", quiet=FALSE, check=NULL, cache=TRUE, purge=FALSE) {

	.carob_environment$purge <- isTRUE(purge)

	if (!file.exists(path)) {
		stop("path does not exist")
	}

	options(carobiner_check=check)
	on.exit(options(carobiner_check=NULL))

	w <- options("warn")
	if (w$warn < 1) {
		on.exit(options(warn=w$warn), add=TRUE)
		options(warn=1)
	}

#	if (group != "") {
#		check_group(group)
#	}

	base <- file.path(path, "scripts")
	ffR <- list.files(file.path(base, group), pattern="\\.R$", full.names=TRUE, recursive=TRUE)
	ff_un <- grepl("^_", basename(ffR))
	ffR <- ffR[!ff_un]
	ffR <- ffR[!grepl(.carob_skip_script_re, ffR)]
	#ffR <- ffR[!grepl("/_removed/", ffR)]
	#ffR <- ffR[basename(ffR) != "template.R"]

	.carob_drop_unpublished_compiled(path)

	if (length(ffR) == 0) {
		return(invisible(TRUE))
	}

	fcsv <- list.files(file.path(path, "data", "clean", group), pattern="_meta.csv$", full.names=TRUE, recursive=TRUE)
	fcsv <- gsub("_nodata", "", fcsv)
	
	if (length(fcsv) == 0) cache = FALSE
	
	if (cache) {
		have_csv <- data.frame(
			group = basename(dirname(fcsv)), 
			URI=tolower(gsub("_meta.csv$", "", basename(fcsv), ignore.case = TRUE)),
			csvfile = fcsv,
			csvtime = file.mtime(fcsv),
			data = TRUE) 
					
		have_R <- data.frame(
			group = basename(dirname(ffR)), 
			URI= tolower(gsub("\\.R$", "", basename(ffR), ignore.case = TRUE)),
			Rfile = ffR,
			Rtime = file.mtime(ffR),
			script = TRUE) 

		have <- merge(have_csv, have_R, by=c("group", "URI"), all=TRUE)

		noscript <- which(is.na(have$script))
		if (length(noscript) > 0) {
			# remove compiled data for which there is no matching script
			for (i in noscript) {
				dff <- list.files(dirname(have$csvfile[i]), pattern=gsub("_meta.csv", "", basename(have$csvfile[i])), full.names=TRUE)
				file.remove(dff)
			}
			have <- have[-noscript, ,drop=FALSE]
		}
		
		fun_stale <- .functions_updated(have, path)
		keep <- which(is.na(have$data) | (have$Rtime > have$csvtime) | fun_stale)
		if (!quiet && any(fun_stale)) {
			fg <- table(have$group[fun_stale])
			gtxt <- if (length(fg) == 1) names(fg) else paste(names(fg), fg, sep=": ", collapse=", ")
			message(paste0("  re-running ", sum(fun_stale), " script(s) due to updated _functions.R (", gtxt, ")"))
		}
		ffR <- have$Rfile[keep]
		
		if (length(ffR) == 0) {
			return(invisible(TRUE))
		}
		
	} else {
		fcsv <- list.files(file.path(path, "data", "clean", group), pattern=".csv$", full.names=TRUE, recursive=TRUE)
		file.remove(fcsv)
		fmsg <- list.files(file.path(path, "data", "messages", group), pattern="\\.csv$", recursive=TRUE, full.names=TRUE)
		file.remove(fmsg)
		feval <- list.files(file.path(path, "data", "evaluation", group), pattern="\\.csv$", recursive=TRUE, full.names=TRUE)
		file.remove(feval)
	}

	ffR <- sort(ffR)
	
	tab <- table(basename(ffR))
	if (any(tab > 1)) {
		dups <- names(tab[tab>1])
		message(paste("duplicate files: ", paste(dups, collapse=", ")))
	}

	carob_script <- function() {FALSE}
	#rm(list=ls(globalenv()))
	for (f in ffR) {
		rm(carob_script)
		if (!quiet) cat(gsub(base, "", f), "\n"); utils::flush.console()
		source(f, local=TRUE)
		if (!exists("carob_script")) {
			stop(basename(f), " does not have a 'carob_script' function", call.=FALSE)
		}
		ok <- FALSE
		try(ok <- tryCatch(
			carob_script(path),
			carob_version_updated = function(e) {
				message("  ", conditionMessage(e), " (retrying)")
				utils::flush.console()
				carob_script(path)
			}
		))
		if (!ok) {
			message(paste("  processing failed: ", basename(f)))
		}
		utils::flush.console()
	}
	
	ffm <- list.files(file.path(path, "data", "messages"), pattern=".csv$", full.names=TRUE, recursive=TRUE)
	if (length(ffm) > 0) {
		msg <- lapply(ffm, utils::read.csv)
		msg <- data.table::rbindlist(msg, fill=TRUE)
		utils::write.csv(as.data.frame(msg), file.path(path, "data", "messages.csv"), row.names=FALSE)
	}

	update_todo(path)
	invisible(TRUE)
}


make_carob <- function(path, group="", quiet=FALSE, check="all", report=FALSE, combine=FALSE, cache=TRUE, purge=FALSE, ...) {

	stopifnot(check_carobiner_version(path))

	get_packages(group)
	message(" === process ==="); utils::flush.console()
	process_carob(path, group=group, quiet=quiet, check=check, cache=cache, purge=purge)
	message(" === compile ==="); utils::flush.console()
	out <- compile_carob(path, group=group, cache=cache, ...)
	if (report) {
		message(" === report ==="); utils::flush.console()
		make_reports(path, group="", cache=TRUE)
	}
	if (!is.null(out)) {
		if (combine) {
			message(" === combine ==="); utils::flush.console()
			combine_compiled(path, ...)
		}
	}
	message(" === done ===")
}


