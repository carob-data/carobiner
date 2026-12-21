
get_elements_from_product <- function(fertab, products) {
	parts <- strsplit(products, "; ", fixed = TRUE)
	used <- unique(unlist(parts))
	used <- used[!is.na(used)]
	stopifnot(all(fertab$name %in% used))
	fertab <- fertab[fertab$name %in% used, c("name", "N", "P", "K", "S")]
	fmat <- as.matrix(fertab[,-1]) / 100
	out <- matrix(0, ncol=4, nrow=length(products))
	colnames(out) <- paste0(c("N", "P", "K", "S"), "_fertilizer")
	for (fertilizer in used) {
		f <- fmat[fertab$name==fertilizer, ]
		stopifnot(!any(is.na(f)))
		i <- which(vapply(parts, function(p) isTRUE(any(p == fertilizer)), logical(1)))
		out[i, ] <- out[i, ] + rep(f, each=length(i))
	}
	out[is.na(products)] <- NA
	out
}


