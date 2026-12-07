\name{getVarMD}
\alias{getVarMD}
\title{
Exract variable level metadata from Define-XML
}
\description{
The getVarMD function supports Define-XML versions 2.0 and 2.1.
It reports unresolved value-list, where-clause and item references used by
value-level conditions. It also reports unknown range comparators.
}
\usage{
getVarMD(filepath)
}
\arguments{
  \item{filepath}{ 
  Character string specifying the file path of Define-XML. 
  }
}
\author{
Ippei Akiya
}
\examples{
## Not run: 
define <- paste0("/path/to/data/directory/",
                "define.xml")
VarMD <- getVarMD(define)
}
