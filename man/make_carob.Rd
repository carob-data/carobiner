\name{make_carob}

\alias{make_carob}
\alias{compile_carob}
\alias{process_carob}
\alias{run_carob}

\title{
Make the Carob database
}

\description{
Make the Carob database. 

\code{run_carob} runs a single Carob script for a dataset. Carob scripts download data to "<path>/data/raw", re-organize the data, check the variable names and controlled vocabulary used, check data types, ranges, and location of the coordinates, and write clean data to "carob/data/clean"

\code{process_carob} runs all the Carob scripts. 

\code{compile_carob} combines all the standardized individual datasets ("tier 1") by "group" ("tier 2") and saves these to "<path>/data/compiled". See \code{\link{make_tier3}} to combine these further ("tier 3")

\code{make_carob} is a convenience function that first runs \code{process_carob} and then runs \code{compile_carob} 
}


\usage{
run_carob(cleanuri, path, group="", quiet=FALSE)
process_carob(path, group="", quiet=FALSE, check=NULL, cache=TRUE, purge=FALSE)
compile_carob(path, group="", split_license=FALSE, zip=FALSE, excel=FALSE, cache=TRUE)
make_carob(path, group="", quiet=FALSE, check="all", report=FALSE, combine=FALSE, cache=TRUE, purge=FALSE, ...)
}
 
\arguments{
  \item{cleanuri}{character. A "clean" URI made with \code{\link[yuri]{simpleURI}}}
  \item{path}{character. Local path to the Carob repo}
  \item{group}{character. group name}
  \item{quiet}{logical. Be quiet?}
  \item{check}{character. "none" to do no checking; "nogeo" to not check coordinates. "all" and all other values to do all checks}
  \item{combine}{logical. Should the compiled group files also be combined into a single zip file?}
  \item{cache}{logical. If \code{TRUE}, datasets are only recompiled if the R script (or a \code{_functions.R} file it uses via \code{\link{get_function}}) has changed after the last compilation}
  \item{report}{logical. Should a html report be created for the datasets?}
  \item{split_license}{logical. Make a separate aggregation for data with a CC license?}
  \item{excel}{logical. Also write the results into an excel file?}
  \item{zip}{logical. zip the aggregated data?}
  \item{purge}{logical. If \code{TRUE}, datasets with the wrong version number are purged (removed)}
  \item{...}{additional arguments passed to compile_carob}
}

\value{
none. Used for the side effect of creating files.
}

\section{Duplicates between datasets}{
Records that are in more than one dataset are identified with two variables that hold one or more \code{dataset_id}s, separated by ";". Variable \code{duplicate_of} is used for a copy that can be dropped; it has the dataset(s) with the preferred copy. Variable \code{duplicate_in} is used for the preferred copy; it has the dataset(s) with the other copies. The logical variable \code{duplicate_keep} is \code{TRUE} for a copy that should be kept, such as a control plot that is shared by several trials, so that each experiment is complete.

\code{compile_carob} drops the records with \code{duplicate_of}, and the long records that belong to them, but only if a dataset with the preferred copy is available. That is, if it has a finished script (not in "_todo", "_rejected", "_duplicates", etc.) and records in "<path>/data/clean", in any group. The preferred copy can thus be in the compiled file of another group. In the files with only CC licensed data, a record is kept if the preferred copy does not have a CC license. If \code{cache=TRUE}, a group is also compiled again if a dataset with the preferred copy has become available, or is no longer available.

Records for which \code{duplicate_keep} is \code{TRUE} are never dropped. They keep their \code{duplicate_of} value in the compiled data, such that they can be removed if that is needed for an analysis.

There is a message with the number of records that were dropped and kept, and for pairs of datasets that are not in sync. That is, if only one of the two is marked, or if the number of marked records or their yields are different. 

There is also a message if all records of a dataset are dropped, because its script can then be moved to "_duplicates". That is not done automatically. This message is also shown if the group did not need to be compiled again.
}

