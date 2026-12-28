\name{make_tier3}

\alias{make_tier3}

\title{
Make tier 3 compilations of the Carob data
}

\description{
Combine the compiled group files (tier 2) into thematic files (tier 3) that are written to \code{data/tier3}.

Tier 1 refers to the standardized individual datasets (\code{data/clean}), and tier 2 to the compilations by group made with \code{\link{compile_carob}} (\code{data/compiled}). Only tier 2 files are used as input.

Weather records from every \code{*_wth.csv} file are written to \code{carob_weather.csv}. Station coordinates from the weather group records are joined on \code{dataset_id} and \code{station_id}.

Soil measurements from every group are written to \code{carob_soil.csv}. All \code{soil_samples} records and long rows are kept. Other groups contribute records and long rows that have a soil measurement. Only variables in the terminag groups \code{soil}, \code{soillife}, \code{location}, and \code{general} are kept. Soil variable methods are written to \code{carob_soil_methods.csv}.

Variety trials are written as one file per crop. The dedicated \code{varieties_*} groups in \code{terms/groups.csv} are the starting compilations. \code{varieties_other} is split by crop. A crop that already occurs in a dedicated group is added to that group's file; every other crop gets its own file. Sweetpotato records are written to \code{carob_varieties_sweetpotato.csv} and are not added to the potato file. Long variety records are written beside the matching crop file.

Duplicates between datasets are not considered here because these are removed from the tier 2 files, see \code{\link{compile_carob}}.

Each non-long data file is accompanied by a metadata file named with \code{_metadata.csv}, containing the compiled metadata rows for the datasets in that file. Long files do not get a separate metadata file.
}


\usage{
make_tier3(path)
}
 
\arguments{
  \item{path}{character. Local path to the Carob repo}
}

\value{
The paths of the data and metadata files written, invisibly.
}

\seealso{\code{\link{enrich}} to merge data from different datasets}
