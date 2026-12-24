\name{pick_variable}

\alias{pick_variable}

\title{
Get a variable that can have different names
}

\description{
Get the values of a variable from a data.frame if the name of that variable is not the same in all files (e.g. "Plot.no" and "Plot.No"), or if some files do not have the variable.
}


\usage{
pick_variable(r, choices, first=FALSE)
}
 
\arguments{
  \item{r}{data.frame}
  \item{choices}{character. The possible name(s) of the variable}
  \item{first}{logical. If \code{FALSE}, an error is given if \code{r} has more than one variable with a name in \code{choices}. If \code{TRUE}, the first match, in the order of \code{choices}, is returned}
}

\value{
character. All values are \code{NA} if none of the \code{choices} is a variable in \code{r}
}


\examples{
r <- data.frame(Plot.No=1:3, yield=c(1.5, 2, 2.5), Yield=4:6)
pick_variable(r, c("Plot.no", "Plot.No"))
pick_variable(r, "height")
# there are two matches 
pick_variable(r, c("Yield", "yield"), first=TRUE)
try(pick_variable(r, c("Yield", "yield")))
}

