\name{enrich}

\alias{enrich}
\alias{enrich_long}
\alias{get_tier2}
\alias{get_related}

\title{
Merge data from different datasets
}

\description{
Functions to make a "tier 3" collection in which data from different datasets are merged, for example to add soil data from one dataset to the yield data in other datasets. The input is "tier 2" data, that is, the data compiled by group with \code{\link{compile_carob}}.

\code{get_tier2} reads the metadata, records and long records of selected datasets from the compiled data of a group. 

\code{get_related} finds the datasets that datasets are linked to with metadata variable \code{related_to} (such as "soil:doi_10.7910_DVN_C6DIIC").

\code{enrich} adds variables from \code{y} to \code{x}. It never changes the number or order of the records in \code{x}, and only fills missing values. 

\code{enrich_long} returns the rows of \code{y} that match a record in \code{x}, to be used as long records. This is for data that do not fit on a single row, such as soil data for several depths. 

Records are only matched between datasets that are in \code{related}, because the same identifier (such as "1") can be used for different things in different datasets.
}

\usage{
get_tier2(path, group, dataset_id=NULL, related_to=NULL)
get_related(meta, role)
enrich(x, y, by, vars, related, links=NULL, fun=NULL, source=NULL, quiet=FALSE)
enrich_long(x, y, by, vars, related, links=NULL, source=NULL)
}
 
\arguments{
  \item{path}{character. Local path to the Carob repo}
  \item{group}{character. group name}
  \item{dataset_id}{character. The datasets to select. If \code{NULL} all datasets are selected}
  \item{related_to}{character. Select datasets that have this in metadata variable \code{related_to}, for example "soil:doi_10.7910_DVN_C6DIIC"}
  \item{meta}{data.frame with metadata}
  \item{role}{character. The role of the related dataset, for example "soil"}
  \item{x}{data.frame with records. It must have variable \code{dataset_id} and the variables in \code{by}}
  \item{y}{data.frame with the records to get data from. It must have variable \code{dataset_id} and the variables in \code{by}}
  \item{by}{character. The variable(s) used to match records, such as "trial_id"}
  \item{vars}{character. The variables to get from \code{y}}
  \item{related}{data.frame with the datasets in \code{x} (\code{dataset_id}) and the datasets in \code{y} (\code{related_id}) that can be matched. See \code{get_related}}
  \item{links}{data.frame for identifiers that are written differently in the two datasets, or \code{NULL}. It must have variables \code{dataset_id}, \code{related_id}, the variable(s) in \code{by} as used in \code{x}, and the same variable(s) as used in \code{y} with prefix "related_". For example \code{trial_id} and \code{related_trial_id}}
  \item{fun}{function to summarize numeric values if several rows in \code{y} match, such as \code{mean}. Missing values are removed first. Other values are only used if they are all the same. If \code{fun} is \code{NULL}, there is an error if several rows match}
  \item{source}{character. The name of the variable in which to store the \code{dataset_id} that the data came from, such as "soil_dataset_id". \code{enrich} does that for the records for which a value was filled}
  \item{quiet}{logical. If \code{FALSE}, the number of records matched and filled is shown for each dataset}
}

\value{
\code{get_tier2}: list with data.frames "meta", "wide", and "long" (\code{NULL} if there are no such data). Together, \code{dataset_id} and \code{record_id} identify a record 

\code{get_related}, \code{enrich} and \code{enrich_long}: data.frame. \code{enrich_long} returns \code{NULL} if there are no matches
}

\seealso{\code{\link{make_tier3}}}

\examples{
x <- data.frame(dataset_id="A", record_id=1:3, trial_id=c("f1", "f1", "f2"), soil_pH=c(5, NA, NA))
y <- data.frame(dataset_id="S", trial_id=c("f1", "f1", "F-2"), soil_pH=c(6, 7, 8))
related <- data.frame(dataset_id="A", related_id="S")
links <- data.frame(dataset_id="A", trial_id="f2", related_id="S", related_trial_id="F-2")
enrich(x, y, "trial_id", "soil_pH", related, links, fun=mean, source="soil_dataset_id")
}
