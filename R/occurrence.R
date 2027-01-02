# Author: Robert J. Hijmans
# Date : December 2009-2011
# Version 1.0
# Licence GPL v3

# 2011-12-04
# implemented trycatch to deal with poor response from GBIF server
# suggestion and changed code provided by John Baumgartner

# 2013-01-15
# translate ISO2 codes to full country names
# add "cloc"

#2014-03-08
# new version, using the json API


.frbind <- function(x, ...) {

	if (! inherits(x, 'data.frame') ) {
		x <- data.frame(x)
	}

	d <- list(...)
	if (length(d) == 0) { return(x) }
	
	for (i in 1:length(d)) {
		
		dd <- d[[i]]
		if (! inherits(dd, 'data.frame')) {
			dd <- data.frame(dd)
		}
		
		cnx <- colnames(x)
		cnd <- colnames(dd)
		
		e <- cnx[(cnx %in% cnd)]	
		for (j in e) {
			if (!all(class(x[,j]) == class(dd[,j]))) {
				x[,j] <- as.character(x[,j])
				dd[,j] <- as.character(dd[,j])
			}
		}
		
		a <- which(!cnd %in% cnx)
		if (length(a) > 0) {
			zz <- dd[NULL, a, drop=FALSE]
			zz[1:nrow(x),] <- NA
			x <- cbind(x, zz)
		}

		b <- which(!cnx %in% cnd)
		if (length(b) > 0) {
			zz <- x[NULL, b, drop=FALSE]
			zz[1:nrow(dd),] <- NA
			dd <- cbind(dd, zz)
		}
		
		x <- rbind(x, dd)		
	}
	x
}


.ccodes <- function() {
	path <- system.file(package="geodata")
	readRDS(file.path(path, "ex/countries.rds"))
}



.getExtGBIF <- function(ext) {
	if (!is.null(ext)) { 
		e <- round(ext(ext), 5)
		global <- ext(-180,180,-90,90)
		ex <- intersect(e, global)
		if (!is.null(ex)) {
			ex <- paste0('&decimalLatitude=', ymin(e),',', ymax(e), '&decimalLongitude=', xmin(e), ',', xmax(e))
		} else {
			warning('invalid extent')
		}
	} else {
		ex <- NULL
	}
	return(ex)
} 

.fixNameGBIF <- function(genus, species) {
	genus <- trimws(genus)
	species <- trimws(species)
	spec <- gsub("   ", " ", species) 
	spec <- gsub("  ", " ", spec) 	
	spec <- gsub(" ", "%20", spec)  # for genus species var. xxx
	spec <- paste(genus, '+', spec, sep='')
	return(spec)
}

# GBIF responses are small, no need for the very long default timeout
.downloadGBIF <- function(url, filename, timeout=600, ...) {
	.downloadDirect(url, filename, quiet=TRUE, msg=FALSE, timeout=timeout, ...)
}


.getOccurrenceQueryGBIF <- function(genus, species, ...) {
	genus <- trimws(genus)
	species <- trimws(species)
	if (species == "") {
		gurl <- paste0("https://api.gbif.org/v1/species/match?name=", genus)
		tmpfile <- tempfile()
		if (!.downloadGBIF(gurl, tmpfile, ...)) return(NULL)
		json <- scan(tmpfile, what="character", quiet=TRUE, sep="\n", encoding="UTF-8")
		try(file.remove(tmpfile), silent=TRUE)
		x <- jsonlite::fromJSON(json)
		key <- x$usageKey
		if (is.null(key)) return(NULL)
		paste0("taxonKey=", key)
	} else {
		paste0("scientificname=", .fixNameGBIF(genus, species))
	}
}

sp_genus <- function(genus, simple=TRUE, ...) {
	gurl <- paste0("https://api.gbif.org/v1/species/match?name=", genus)
	tmpfile <- tempfile()
	if (!.downloadGBIF(gurl, tmpfile, ...)) return(NULL)
	json <- scan(tmpfile, what="character", quiet=TRUE, sep="\n",  encoding = "UTF-8")
	try(file.remove(tmpfile), silent=TRUE)
	json <- chartr("\a\v", "  ", json)
	x <- jsonlite::fromJSON(json)
	x <- as.data.frame(x)
	key <- x[(tolower(x$rank)) == "genus", "genusKey"]

	res <- list()
	off <- 0
	i <- 1
	while (TRUE) {
		surl <- paste0("https://api.gbif.org/v1/species/search?rank=SPECIES&highertaxon_key=", key, "&offset=", off, "&limit=1000")
		tmpfile <- tempfile()
		if (!.downloadGBIF(surl, tmpfile, ...)) return(NULL)
		json <- scan(tmpfile, what="character", quiet=TRUE, sep="\n",  encoding = "UTF-8")
		try(file.remove(tmpfile), silent=TRUE)
		x <- jsonlite::fromJSON(json)
		res[[i]] <- as.data.frame(x$results)
		if ( x$endOfRecords ) break;
		i <- i + 1;
		off <- off + 1000
	}
	res <- do.call(rbind, res)
	if (simple) {
		return(sort(unique(res$species)))
	}
	res$higherClassificationMap <- NULL
	res$nomenclaturalStatus <- NULL
	res$descriptions <- NULL
	res$numOccurrences <- NULL
#	res$descriptions <- sapply(res$descriptions, function(i) paste(unlist(i), collapse="; "))
	res$habitats <- sapply(res$habitats, function(i) paste(unlist(i), collapse="; "))
	res$threatStatuses <- sapply(res$threatStatuses, function(i) paste(unlist(i), collapse="; "))
	res$vernacularNames <- sapply(res$vernacularNames, function(i) {
			if (ncol(i) > 0) {
				paste(sort(unique(i[,1])), collapse="; ")
			} else {
				""
			}
		}
	)
	res
}


# get a response from the GBIF API. Try again, after a pause, if that fails
# returns NULL if there is no valid response after "ntries" attempts
.getGBIF <- function(url, ntries, records=FALSE, ...) {
	tmpfile <- tempfile(fileext=".json")
	on.exit(unlink(tmpfile))
	for (i in 1:ntries) {
		if (i > 1) Sys.sleep(min(2^(i-2), 60))
		if (.downloadGBIF(url, tmpfile, ...)) {
			x <- try({
				json <- scan(tmpfile, what="character", quiet=TRUE, sep="\n",  encoding = "UTF-8")
				jsonlite::fromJSON(chartr("\a\v", "  ", json))
			}, silent=TRUE)
			unlink(tmpfile)
			if (is.list(x) && (!is.null(x$count)) && ((!records) || is.data.frame(x$results))) {
				return(x)
			}
		}
	}
	NULL
}


sp_occurrence <- function(genus, species="", ext=NULL, args=NULL, geo=TRUE, removeZeros=FALSE, download=TRUE, ntries=5, nrecs=300, start=1, end=Inf, fixnames=TRUE, sv=FALSE, ...) {
	
	
	if (! requireNamespace("jsonlite")) { stop("You need to install the jsonlite package to use this function") }

	ex <- .getExtGBIF(ext)
	taxq <- .getOccurrenceQueryGBIF(genus, species, ...)
	if (is.null(taxq)) return(NULL)
	if (geo) { cds <- "&hasCoordinate=true" } else { cds <- "" }

	base <- "https://api.gbif.org/v1/occurrence/search?"
	
	if (!is.null(args)) {
		args <- trimws(as.character(args))
		args <- gsub(" ", "%20", args)
		args <- paste0("&", paste(args, collapse="&"))
	}
	
	ntries <- min(max(ntries, 1), 100)

	url1 <- paste(base, taxq, "&limit=1", cds, ex, args, sep="")
	x <- .getGBIF(url1, ntries, ...)
	if (is.null(x)) return(NULL)
	if (!download) {
		return(x$count)
	}
	
	ntot <- x$count
	if (ntot == 0) {
		message("no records found")
		return(NULL)
	}
	start <- max(1, start)
	end <- min(end, ntot)
	stopifnot(start <= end)

	# if (end > 100000) {
	# 	stop("GBIF does not allow using this service for record numbers that are > 100,000. Try delimiting the query with arguments 'ext', 'args', or 'start' and 'end'.")
	# }

	ntot <- (end-start)+1
	message(ntot, " records found")
	if (ntot <= 0) {
		return(NULL)
	}

	if (end > 100000) {
		stop("The record number is larger than the maximum allowed via this service (100,000). Try delimiting the query with arguments 'ext' or 'args'")
	}
	if (end > 10000) {
		message("GBIF can be very slow for record numbers above 10,000. Consider using 'sp_occurrence_split'")
	}

	nrecs <- min(max(nrecs, 1), 300)
	url1 <- paste(base, taxq, "&limit=", format(nrecs, scientific=FALSE), cds, ex, args, sep="")
	
	g <- list()
	breakout <- incomplete <- FALSE
	np <- i <- 1
	while (TRUE) {
		if (start+nrecs > end) {
			nrecs <- end - start + 1
			url1 <- paste(base, taxq, "&limit=", format(nrecs, scientific=FALSE), cds, ex, args, sep="")
			breakout <- TRUE
		}
	
		aurl <- paste(url1, "&offset=", format(start-1, scientific=FALSE), sep="")

		if (np > 20) {
			np <- 1
			message("")
		}
		message(paste(format(start, scientific=FALSE), "-", sep=""), appendLF = FALSE) 
		utils::flush.console()
		np <- np + 1
		
		x <- .getGBIF(aurl, ntries, records=TRUE, ...)
		if (is.null(x)) {
			incomplete <- TRUE
			break
		}
		r <- x$results
		ok <- !(sapply(r, function(i) class(i)[1]) %in% c("data.frame", "list"))
		r <- r[, ok]
		rownames(r) <- NULL
		g[[i]] <- r
		start <- start + nrecs
		i <- i + 1
		if (breakout) break
		if (x$endOfRecords) break
	}
	if (incomplete) {
		message("")
	} else {
		message(end) 
	}
	ndown <- sum(unlist(lapply(g, nrow)))
	message(ndown, " records downloaded")
	if (incomplete) {
		# the class allows sp_occurrence_split to detect this
		msg <- paste0("incomplete data: GBIF did not return records ", format(start, scientific=FALSE), " to ", format(end, scientific=FALSE), " after ", ntries, " tries")
		warning(structure(class=c("geodata_incomplete", "warning", "condition"), list(message=msg, call=sys.call())))
	}

	if (length(g) == 0) {
		return(NULL)
	} else if (length(g) == 1) {
		z <- g[[1]]
	} else {
		z <- do.call(.frbind, g)
	}
	lat <- "decimalLatitude"
	lon <- "decimalLongitude"
	cn <- colnames(z)	
	if ((lat %in% cn) & (lon %in% cn)) {
		z[,lon] <- gsub(",", ".", z[,lon])
		z[,lat] <- gsub(",", ".", z[,lat])
		z[,lon] <- as.numeric(z[,lon])
		z[,lat] <- as.numeric(z[,lat])
		k <- apply(z[ ,c(lon, lat)], 1, function(x) isTRUE(any(x==0)))
		
		if (removeZeros) {
			if (geo) {
				z <- z[!k, ]
			} else {
				z[k, c(lat, lon)] <- NA 
			}
		} else {
			z[k, c(lat, lon)] <- NA 
		}
	} 
	
	if (fixnames && (nrow(z) > 0)) {
		cn <- gsub("decimalLatitude", "lat", cn)
		cn <- gsub("decimalLongitude", "lon", cn)
		cn <- gsub("stateProvince", "adm1", cn)
		cn <- gsub("county", "adm2", cn)
		cn <- gsub("countryCode", "ISO2", cn)
		colnames(z) <- cn
		if ("ISO2" %in% cn) {
			z$fullCountry <- z$country
			iso <- .ccodes()
			i <- match(z$ISO2, iso[, "ISO2"])
			z$country <- iso[i, 1]
			z$country[is.na(z$ISO2)] <- NA
		}
		
		vrs <- c("locality", "stateProvince", "county", "country", "continent") 
		vrs <- vrs[vrs %in% colnames(z)]
		if (length(vrs) > 0) {
			fullloc <- trimws(as.matrix(z[, vrs]))
			fullloc <- apply(fullloc, 1, function(x) paste(x, collapse=", "))
			fullloc <- gsub("NA, ", "", fullloc)
			fullloc <- gsub(", NA", "", fullloc)
			fullloc <- gsub("\"", "", fullloc)
			z$cloc <- fullloc
		} else {
			z$cloc <- NA
		}
	}	

	z <- z[, sort(colnames(z))]
	d <- as.Date(Sys.time())
	z <- cbind(z, downloadDate=d)	

        if (sv) {
          xcoor <- ifelse(fixnames, "lon", "decimalLongitude")
          ycoor <- ifelse(fixnames, "lat", "decimalLatitude")
          z <- vect(z, geom=c(xcoor, ycoor), keepgeom=TRUE, crs="epsg:4326")
        }

	return(z)
}

#p <- sp_occurrence("solanum", "cantense")
#pp <- sp_occurrence("solanum", "cantense", fix=F)

#sa <- gbif("solanum", "*")
#sa <- gbif("solanum", "acaule*")
#sa <- gbif("solanum", "acaule var acaule")


.stop_split <- function(tile) {
	stop("could not get all data from GBIF for area: ", tile, "\nRun the function again (with 'overwrite=FALSE') to continue where it stopped", call.=FALSE)
}

.run_sp_occurrence_batch <- function(genus, species="", path=".", ext=c(-180,180,-90,90), args=NULL, geo=TRUE, removeZeros=FALSE, ntries=5, nrecs=300, fixnames=TRUE, prefix=NULL, ...) {

	dir.create(file.path(path, "gbif"), showWarnings=FALSE, recursive=TRUE)
	r <- rast(nrow=2, ncol=2, extent=ext)
	p <- as.polygons(r)
	for (i in 1:nrow(p)) {
		itr <- paste0(prefix, i)
		fit <- file.path(path, "gbif", paste0(itr, ".rds"))
		if (!file.exists(fit)) {
			ep <- ext(p[i])
			obs <- geodata::sp_occurrence(genus, species, download=FALSE, ext=ep, args=args, geo=geo, ntries=ntries, ...)
			if (is.null(obs)) .stop_split(itr)
			# GBIF is very slow for, and may refuse, record numbers above 10,000. 
			# Very small areas are not split as they may have many records for a single location
			if ((obs >= 10000) && (max(xmax(ep)-xmin(ep), ymax(ep)-ymin(ep)) > 0.01)) {
				message(paste0(itr, ": split (", obs, ")")); utils::flush.console()
				d <- .run_sp_occurrence_batch(genus, species, path=path, ext=ep, args=args, geo=geo, removeZeros=removeZeros, ntries=ntries, nrecs=nrecs, fixnames=fixnames, prefix=itr, ...)
			} else if (obs > 0) {
				message(paste0(itr, ":")); utils::flush.console()
				d <- tryCatch(
					geodata::sp_occurrence(genus, species, download=TRUE, ext=ep, args=args, 
						geo=geo, removeZeros=removeZeros, ntries=ntries, nrecs=nrecs, 
						fixnames=fixnames, ...), 
					geodata_incomplete=function(w) NULL)
				if (is.null(d)) .stop_split(itr)
				saveRDS(d, fit)
			} else {
				message(paste0(itr, ": no records")); utils::flush.console()
			}
		} else {
			message(paste0(itr, ": exists")); utils::flush.console()
		}
	}
}



.sp_occurrence_tiles <- function(path, prefix) {
	# tile names are the prefix followed by one digit (1 to 4) for each split
	ff <- list.files(file.path(path, "gbif"), full.names=TRUE)
	b <- basename(ff)
	ff[startsWith(b, prefix) & grepl("^[1-4]+\\.rds$", substring(b, nchar(prefix)+1))]
}


sp_occurrence_split <- function(genus, species="", path=".", ext=c(-180,180,-90,90), args=NULL, geo=TRUE, removeZeros=FALSE, ntries=5, nrecs=300, fixnames=TRUE, prefix=NULL, sv=FALSE, overwrite=FALSE, ...) {

	if (is.null(prefix)) {
		prefix <- tolower(paste0(genus, "_", species, "_"))
		fout <- file.path(path, "gbif", paste0(genus, "_", species, ".rds"))
	} else {
		fout <- file.path(path, "gbif", paste0(prefix, ".rds"))
	}
	if (overwrite) {
		file.remove(c(fout[file.exists(fout)], .sp_occurrence_tiles(path, prefix)))
	}
	if (file.exists(fout)) {
		message("using existing file. Use 'overwrite=TRUE' to download the data again")
		out <- readRDS(fout)
	} else {
		.run_sp_occurrence_batch(genus, species, path=path, ext=ext, args=args, geo=geo, removeZeros=removeZeros, ntries=ntries, nrecs=nrecs, fixnames=fixnames, prefix=prefix, ...)

		message("combining")
		ff <- .sp_occurrence_tiles(path, prefix)
		if (length(ff) == 0) return(NULL)
		out <- lapply(ff, readRDS)
		out <- do.call(.frbind, out)
		out <- unique(out)
		saveRDS(out, fout)
	}

	if (sv) {
          xcoor <- ifelse(fixnames, "lon", "decimalLongitude")
          ycoor <- ifelse(fixnames, "lat", "decimalLatitude")
          out <- vect(out, geom=c(xcoor, ycoor), keepgeom=TRUE, crs="epsg:4326")
        }

	return(out)
}


#x = sp_occurrence_batch("Anas", "acuta")
