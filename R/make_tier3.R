# Author: Robert Hijmans
# December 2026
# License GPL3


.tier3_read <- function(f) {
	# Read every column as character so dates and identifiers are not coerced when tables are bound
	data.table::fread(f, showProgress=FALSE, na.strings="NA", data.table=TRUE, colClasses="character")
}


.tier3_write <- function(x, f) {
	x <- .drop_all_na(x)
	data.table::fwrite(x, f, row.names=FALSE)
	message(basename(f), ": ", nrow(x), " rows, ", ncol(x), " columns")
	invisible(f)
}


.tier3_bind <- function(lst) {
	lst <- lst[!vapply(lst, is.null, logical(1))]
	lst <- lst[vapply(lst, nrow, integer(1)) > 0]
	if (length(lst) == 0) {
		return(NULL)
	}
	data.table::rbindlist(lst, use.names=TRUE, fill=TRUE)
}


.tier3_slug <- function(x) {
	x <- tolower(trimws(as.character(x)))
	x <- gsub("[^a-z0-9]+", "-", x)
	gsub("^-|-$", "", x)
}


.tier3_has_value <- function(x, cols) {
	cols <- intersect(cols, names(x))
	if (length(cols) == 0 || nrow(x) == 0) {
		return(rep(FALSE, nrow(x)))
	}
	hit <- rep(FALSE, nrow(x))
	for (nm in cols) {
		v <- x[[nm]]
		if (is.character(v)) {
			hit <- hit | (!is.na(v) & nzchar(trimws(v)))
		} else {
			hit <- hit | !is.na(v)
		}
	}
	hit
}


.tier3_soil_cols <- function(nms) {
	cols <- grep("^soil_", nms, value=TRUE)
	setdiff(cols, c("soil_amendment", "soil_amendment_type"))
}


.tier3_groups <- function(cpath) {
	ff <- list.files(cpath, pattern="^carob_.+_latest\\.csv$")
	ff <- ff[!grepl("-cc\\.csv$", ff)]
	sub("^carob_(.+)_latest\\.csv$", "\\1", ff)
}


.tier3_varieties_groups <- function() {
	f <- system.file("terms/groups.csv", package="carobiner")
	groups <- utils::read.csv(f, stringsAsFactors=FALSE)$name
	groups[grepl("^varieties_", groups) & groups != "varieties_other"]
}


.tier3_add_group <- function(x, group) {
	x$group <- group
	data.table::setcolorder(x, c("group", setdiff(names(x), "group")))
	x
}


.tier3_weather <- function(cpath, tpath) {
	ff <- list.files(cpath, pattern="^carob_.+_latest_wth\\.csv$", full.names=TRUE)
	ff <- ff[!grepl("-cc\\.csv$", ff)]
	if (length(ff) == 0) {
		message("no compiled weather files")
		return(character(0))
	}
	lst <- lapply(ff, function(f) {
		grp <- sub("^carob_(.+)_latest_wth\\.csv$", "\\1", basename(f))
		w <- .tier3_read(f)
		if (grp == "weather") {
			rf <- file.path(cpath, "carob_weather_latest.csv")
			if (file.exists(rf) && all(c("dataset_id", "station_id") %in% names(w))) {
				rec <- .tier3_read(rf)
				if (all(c("dataset_id", "station_id") %in% names(rec))) {
					add <- setdiff(names(rec), names(w))
					if (length(add) > 0) {
						rec <- rec[, c("dataset_id", "station_id", add), with=FALSE]
						w <- merge(w, rec, by=c("dataset_id", "station_id"), all.x=TRUE, sort=FALSE)
					}
				}
			}
		}
		.tier3_add_group(w, grp)
	})
	wth <- .tier3_bind(lst)
	out <- file.path(tpath, "carob_weather.csv")
	.tier3_write(wth, out)
	out
}


.tier3_soil_rows <- function(f, group, record_type, keep_all) {
	if (!file.exists(f)) {
		return(NULL)
	}
	x <- .tier3_read(f)
	if (!keep_all) {
		x <- x[.tier3_has_value(x, .tier3_soil_cols(names(x))), ]
	}
	if (nrow(x) == 0) {
		return(NULL)
	}
	x$record_type <- record_type
	.tier3_add_group(x, group)
}


.tier3_soil <- function(cpath, tpath) {
	grps <- .tier3_groups(cpath)
	meas <- list()
	meth <- list()
	for (grp in grps) {
		keep_all <- identical(grp, "soil_samples")
		meas[[length(meas) + 1]] <- .tier3_soil_rows(
			file.path(cpath, paste0("carob_", grp, "_latest.csv")), grp, "records", keep_all)
		meas[[length(meas) + 1]] <- .tier3_soil_rows(
			file.path(cpath, paste0("carob_", grp, "_latest_long.csv")), grp, "long", keep_all)
		mf <- file.path(cpath, paste0("carob_", grp, "_latest_meta_variable.csv"))
		if (file.exists(mf)) {
			meth[[length(meth) + 1]] <- .tier3_add_group(.tier3_read(mf), grp)
		}
	}
	out <- character(0)
	soil <- .tier3_bind(meas)
	if (!is.null(soil)) {
		# Same vocabulary groups carobiner uses for soil checks, plus location and soillife
		vocal::set_vocabulary(carob_vocabulary(), quiet=TRUE)
		keep <- vocal::accepted_variables(c("soil", "soillife", "location", "general"))$name
		keep <- unique(keep[keep %in% names(soil)])
		dropped <- setdiff(names(soil), keep)
		message("carob_soil kept ", length(keep), " vocabulary columns")
		message("carob_soil dropped ", length(dropped), " columns: ", paste(dropped, collapse=", "))
		soil <- soil[, keep, with=FALSE]
		f <- file.path(tpath, "carob_soil.csv")
		.tier3_write(soil, f)
		out <- c(out, f)
	}
	methods <- .tier3_bind(meth)
	if (!is.null(methods)) {
		f <- file.path(tpath, "carob_soil_methods.csv")
		.tier3_write(methods, f)
		out <- c(out, f)
	}
	out
}


.tier3_assign_crop <- function(lng, wide) {
	rec <- unique(data.frame(
		dataset_id=as.character(wide$dataset_id),
		record_id=as.character(wide$record_id),
		crop_rec=as.character(wide$crop),
		stringsAsFactors=FALSE
	))
	lng$dataset_id <- as.character(lng$dataset_id)
	lng$record_id <- as.character(lng$record_id)
	lng$trial_id <- as.character(lng$trial_id)
	lng$trial_id[is.na(lng$trial_id)] <- ""

	trial_id <- as.character(wide$trial_id)
	trial_id[is.na(trial_id)] <- ""
	key <- paste(as.character(wide$dataset_id), trial_id, sep="\n")
	crop_vals <- as.character(wide$crop)
	by_trial <- split(crop_vals, key)
	crop_trial <- vapply(by_trial, function(z) {
		u <- unique(z[!is.na(z) & nzchar(trimws(z))])
		if (length(u) == 1L) u else NA_character_
	}, character(1))
	trial <- data.frame(
		dataset_id=as.character(sub("\n.*$", "", names(crop_trial))),
		trial_id=as.character(sub("^[^\n]*\n", "", names(crop_trial))),
		crop_trial=unname(crop_trial),
		stringsAsFactors=FALSE
	)
	trial <- trial[!is.na(trial$crop_trial), , drop=FALSE]
	lng <- merge(lng, rec, by=c("dataset_id", "record_id"), all.x=TRUE, sort=FALSE)
	lng <- merge(lng, trial, by=c("dataset_id", "trial_id"), all.x=TRUE, sort=FALSE)
	crop <- as.character(lng$crop_rec)
	miss <- is.na(crop) | !nzchar(trimws(crop))
	crop[miss] <- as.character(lng$crop_trial[miss])
	lng$crop <- crop
	lng$crop_rec <- NULL
	lng$crop_trial <- NULL
	lng
}


.tier3_varieties <- function(cpath, tpath) {
	varieties_groups <- .tier3_varieties_groups()
	other_f <- file.path(cpath, "carob_varieties_other_latest.csv")
	other <- if (file.exists(other_f)) .tier3_read(other_f) else NULL
	other_long_f <- file.path(cpath, "carob_varieties_other_latest_long.csv")
	other_long <- NULL
	if (!is.null(other) && file.exists(other_long_f)) {
		other_long <- .tier3_assign_crop(.tier3_read(other_long_f), other)
	}

	# crop values already stored in a dedicated varieties group stay with that group
	crop_group <- list()
	for (grp in varieties_groups) {
		f <- file.path(cpath, paste0("carob_", grp, "_latest.csv"))
		if (!file.exists(f)) next
		crops <- unique(.tier3_read_crop(f))
		crops <- crops[!is.na(crops) & nzchar(trimws(crops))]
		# sweetpotato stays separate from the potato group
		if (identical(grp, "varieties_potato")) {
			crops <- crops[crops != "sweetpotato"]
		}
		for (cr in crops) {
			crop_group[[cr]] <- grp
		}
	}

	out <- character(0)
	used_crops <- character(0)
	# sweetpotato rows found inside the potato compilation
	potato_sweet <- NULL
	potato_sweet_long <- NULL
	for (grp in varieties_groups) {
		f <- file.path(cpath, paste0("carob_", grp, "_latest.csv"))
		if (!file.exists(f)) next
		crop_name <- sub("^varieties_", "", grp)
		wide <- .tier3_read(f)
		if (identical(grp, "varieties_potato") && "crop" %in% names(wide)) {
			sweet <- !is.na(wide$crop) & wide$crop == "sweetpotato"
			if (any(sweet)) {
				potato_sweet <- wide[sweet, ]
				wide <- wide[!sweet, ]
			}
		}
		parts <- list(.tier3_add_group(wide, grp))
		group_crops <- names(crop_group)[unlist(crop_group, use.names=FALSE) == grp]
		if (!is.null(other) && length(group_crops) > 0) {
			take <- other$crop %in% group_crops
			if (any(take)) {
				parts[[2]] <- .tier3_add_group(other[take, ], "varieties_other")
				used_crops <- c(used_crops, unique(as.character(other$crop[take])))
			}
		}
		dest <- file.path(tpath, paste0("carob_varieties_", .tier3_slug(crop_name), ".csv"))
		.tier3_write(.tier3_bind(parts), dest)
		out <- c(out, dest)

		lf <- file.path(cpath, paste0("carob_", grp, "_latest_long.csv"))
		lparts <- list()
		if (file.exists(lf)) {
			lng0 <- .tier3_read(lf)
			if (identical(grp, "varieties_potato")) {
				lng0 <- .tier3_assign_crop(lng0, .tier3_read(f))
				sweet <- !is.na(lng0$crop) & lng0$crop == "sweetpotato"
				if (any(sweet)) {
					potato_sweet_long <- lng0[sweet, ]
					potato_sweet_long$crop <- NULL
					lng0 <- lng0[!sweet, ]
				}
				lng0$crop <- NULL
			}
			lparts[[1]] <- .tier3_add_group(lng0, grp)
		}
		if (!is.null(other_long) && length(group_crops) > 0) {
			take <- other_long$crop %in% group_crops
			take[is.na(take)] <- FALSE
			if (any(take)) {
				add_long <- other_long[take, ]
				add_long$crop <- NULL
				lparts[[length(lparts) + 1]] <- .tier3_add_group(add_long, "varieties_other")
			}
		}
		lng <- .tier3_bind(lparts)
		if (!is.null(lng)) {
			destl <- file.path(tpath, paste0("carob_varieties_", .tier3_slug(crop_name), "_long.csv"))
			.tier3_write(lng, destl)
			out <- c(out, destl)
		}
		rm(parts, lparts, lng)
		gc(verbose=FALSE)
	}

	if (!is.null(other) || !is.null(potato_sweet)) {
		rest <- character(0)
		if (!is.null(other)) {
			rest <- setdiff(unique(other$crop), used_crops)
		}
		if (!is.null(potato_sweet)) {
			rest <- unique(c(rest, "sweetpotato"))
		}
		rest <- rest[!is.na(rest) & nzchar(trimws(rest))]
		for (cr in rest) {
			slug <- .tier3_slug(cr)
			if (!nzchar(slug)) slug <- "unknown"
			dest <- file.path(tpath, paste0("carob_varieties_", slug, ".csv"))
			cparts <- list()
			if (!is.null(other) && any(other$crop %in% cr)) {
				cparts[[1]] <- .tier3_add_group(other[!is.na(other$crop) & other$crop == cr, ], "varieties_other")
			}
			if (identical(cr, "sweetpotato") && !is.null(potato_sweet)) {
				cparts[[length(cparts) + 1]] <- .tier3_add_group(potato_sweet, "varieties_potato")
			}
			.tier3_write(.tier3_bind(cparts), dest)
			out <- c(out, dest)
			lparts <- list()
			if (!is.null(other_long)) {
				subl <- other_long[!is.na(other_long$crop) & other_long$crop == cr, ]
				if (nrow(subl) > 0) {
					subl$crop <- NULL
					lparts[[1]] <- .tier3_add_group(subl, "varieties_other")
				}
			}
			if (identical(cr, "sweetpotato") && !is.null(potato_sweet_long)) {
				lparts[[length(lparts) + 1]] <- .tier3_add_group(potato_sweet_long, "varieties_potato")
			}
			lng <- .tier3_bind(lparts)
			if (!is.null(lng)) {
				destl <- file.path(tpath, paste0("carob_varieties_", slug, "_long.csv"))
				.tier3_write(lng, destl)
				out <- c(out, destl)
			}
		}
		blank <- is.na(other$crop) | !nzchar(trimws(other$crop))
		if (any(blank)) {
			dest <- file.path(tpath, "carob_varieties_unknown.csv")
			.tier3_write(.tier3_add_group(other[blank, ], "varieties_other"), dest)
			out <- c(out, dest)
		}
	}
	out
}


.tier3_read_crop <- function(f) {
	data.table::fread(f, select="crop", showProgress=FALSE, na.strings="NA", colClasses="character")$crop
}


.tier3_metadata <- function(cpath) {
	ff <- list.files(cpath, pattern="^carob_.+_latest_metadata\\.csv$", full.names=TRUE)
	ff <- ff[!grepl("-cc\\.csv$", ff)]
	if (length(ff) == 0) {
		return(NULL)
	}
	.tier3_bind(lapply(ff, .tier3_read))
}


.tier3_write_metadata <- function(datafile, meta) {
	if (is.null(meta) || !file.exists(datafile)) {
		return(NULL)
	}
	cols <- names(data.table::fread(datafile, nrows=0))
	sel <- intersect(c("dataset_id", "group"), cols)
	if (!("dataset_id" %in% sel)) {
		return(NULL)
	}
	d <- data.table::fread(datafile, select=sel, showProgress=FALSE, colClasses="character")
	ids <- unique(as.character(d$dataset_id))
	ids <- ids[!is.na(ids) & nzchar(ids)]
	m <- meta[meta$dataset_id %in% ids, , drop=FALSE]
	if ("group" %in% names(d) && "carob_group" %in% names(m) && nrow(m) > 0) {
		pair <- paste(as.character(d$dataset_id), as.character(d$group), sep="\n")
		keep <- paste(as.character(m$dataset_id), as.character(m$carob_group), sep="\n") %in% unique(pair)
		# keep a metadata row when the dataset is present but its group label does not match
		matched_ids <- unique(as.character(m$dataset_id[keep]))
		keep <- keep | !(as.character(m$dataset_id) %in% matched_ids)
		m <- m[keep, , drop=FALSE]
	}
	m <- m[!duplicated(paste(m$dataset_id, m$carob_group, sep="\n")), , drop=FALSE]
	outfile <- sub("\\.csv$", "_metadata.csv", datafile)
	data.table::fwrite(m, outfile, row.names=FALSE)
	message(basename(outfile), ": ", nrow(m), " rows, ", ncol(m), " columns")
	outfile
}


make_tier3 <- function(path) {
	cpath <- file.path(path, "data", "compiled")
	tpath <- file.path(path, "data", "tier3")
	if (!dir.exists(cpath)) {
		stop("compiled (tier 2) data not found: ", cpath)
	}
	dir.create(tpath, showWarnings=FALSE, recursive=TRUE)

	old <- list.files(tpath, pattern="^carob_(weather|soil|varieties_).+\\.csv$", full.names=TRUE)
	if (length(old) > 0) {
		file.remove(old)
	}

	written <- c(
		.tier3_weather(cpath, tpath),
		.tier3_soil(cpath, tpath),
		.tier3_varieties(cpath, tpath)
	)
	meta <- .tier3_metadata(cpath)
	meta_files <- vapply(written, function(f) {
		# long records share the metadata of the matching non-long file
		if (grepl("_long\\.csv$", f)) {
			return(NA_character_)
		}
		out <- .tier3_write_metadata(f, meta)
		if (is.null(out)) NA_character_ else out
	}, character(1))
	meta_files <- meta_files[!is.na(meta_files)]
	invisible(c(written, meta_files))
}
