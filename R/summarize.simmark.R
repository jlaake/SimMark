# Summarize results from  proc simulate in program MARK.  
#' 
#' Passes arguments from MARK output file to read in binary results file and return summary
#' 
#' @param model model result
#' @param filename name of binary file containing simulation values
#' @return results: summarized simulation results
#' @author Gary White,Jeff Laake
#' @export
#' @seealso \code{\link{simmark}}
summarize.simmark <- function(model,filename)
{
read_fortran_records_to_array <- function(file, nestimates, endian = "little") {
  con <- file(file, "rb")
  on.exit(close(con))
  records <- list()
  repeat {
    # Read leading record marker
    marker <- readBin(con, integer(), size = 4, n = 1, endian = endian)
    # EOF reached
    if (length(marker) == 0) break
    # Expected number of bytes in the record
    expected_bytes <- nestimates * 8
    if (marker != expected_bytes) {
      stop("Record length mismatch: expected ", expected_bytes,
           " bytes but record marker says ", marker)
    }
    # Read the data block
    vals <- readBin(con, numeric(), size = 8, n = nestimates, endian = endian)
    # Skip trailing marker
    readBin(con, integer(), size = 4, n = 1, endian = endian)
    # Store
    records[[length(records) + 1]] <- vals
  }
  # Convert list ? matrix
    out <- do.call(rbind, records)
  #
  # create column names depending on values of arguments
  #
    cnames=c("-2logL","FletcherChat","Deviance","df.data","df.dev","df.model",paste("BetaTrue",1:ncovs,sep=""),paste("BetaEst",1:ncovs,sep=""),paste("BetaSE",1:ncovs,sep=""))
    if(nlogit>0)  cnames=c(cnames,paste("RealTrue",1:nlogit,sep=""),paste("RealEst",1:nlogit,sep=""),paste("RealSE",1:nlogit,sep=""))
    if(nderived>0)cnames=c(cnames,paste("DerivedEst",1:nderived,sep=""),paste("DerivedSE",1:nderived,sep=""))  
    colnames(out) <- cnames
  return(out)
}

#
# read in outfile and search for R Variable Values:
# read in next 3 lines until ; and execute them and then call function to summarize
# and store summary in model results
#
# ncovs,nlogit and nderived are set with eval below they are assigned a value NULL to
# prevent check note
ncovs=NULL
nlogit=NULL
nderived=NULL
outfile=paste(model$output,".out",sep="")
out=readLines(outfile)  
x=grep("R Variable Values:",out,fixed=TRUE)
if(length(x)!=0)
{
  eval(parse(text=out[x+1]))
  eval(parse(text=out[x+2]))
  eval(parse(text=out[x+3]))
  # First 6 values are -2logL, FletcherChat deviance, ndf, ndfdev, and estimated number of parameters
  nestimates=6+(ncovs*3+nlogit*3+nderived*2)
  model$simresults = read_fortran_records_to_array(filename,nestimates)
  
  # compute summaries of betas and reals
  beta_true=grep("BetaTrue",colnames(model$simresults))
  dfbeta=matrix(NA,ncol=6,nrow=length(beta_true))
  dfbeta[,1]=colMeans(model$simresults[,beta_true,drop=FALSE])
  beta_est=grep("BetaEst",colnames(model$simresults))
  dfbeta[,2]=colMeans(model$simresults[,beta_est,drop=FALSE])
  beta_se=grep("BetaSE",colnames(model$simresults))
  dfbeta[,3]=colMeans(model$simresults[,beta_se,drop=FALSE])
  dfbeta[,4]=sqrt(diag(var(model$simresults[,beta_est,drop=FALSE])))
  dfbeta[,5]=apply(model$simresults[,beta_est,drop=FALSE],2,min)
  dfbeta[,6]=apply(model$simresults[,beta_est,drop=FALSE],2,max)
  row.names(dfbeta)=names(model$beta.values)
  colnames(dfbeta)=c("True Beta","Mean Est","Mean SE","StdDev Est","Minimum","Maximum")
  
  real_true=grep("RealTrue",colnames(model$simresults))
  dfreal=matrix(NA,ncol=6,nrow=length(real_true))
  dfreal[,1]=colMeans(model$simresults[,real_true,drop=FALSE])
  real_est=grep("RealEst",colnames(model$simresults))
  dfreal[,2]=colMeans(model$simresults[,real_est,drop=FALSE])
  real_se=grep("RealSE",colnames(model$simresults))
  dfreal[,3]=colMeans(model$simresults[,real_se,drop=FALSE])
  dfreal[,4]=sqrt(diag(var(model$simresults[,real_est,drop=FALSE])))
  dfreal[,5]=apply(model$simresults[,real_est,drop=FALSE],2,min)
  dfreal[,6]=apply(model$simresults[,real_est,drop=FALSE],2,max)
  row.names(dfreal)=rownames(model$simplify$design.matrix)
  colnames(dfreal)=c("True real","Mean Est","Mean SE","StdDev Est","Minimum","Maximum")
  
  derived_est=grep("DerivedEst",colnames(model$simresults))
  if(length(derived_est)>0)
  {
    dfderived=matrix(NA,ncol=6,nrow=length(derived_est))
    dfderived[,1]=colMeans(model$simresults[,derived_est,drop=FALSE])
    dfderived[,2]=apply(model$simresults[,derived_est,drop=FALSE],2,median)
    derived_se=grep("DerivedSE",colnames(model$simresults))
    dfderived[,3]=colMeans(model$simresults[,derived_se,drop=FALSE])
    dfderived[,4]=sqrt(diag(var(model$simresults[,derived_est,drop=FALSE])))
    dfderived[,5]=apply(model$simresults[,derived_est,drop=FALSE],2,min)
    dfderived[,6]=apply(model$simresults[,derived_est,drop=FALSE],2,max)
    row.names(dfderived)=sapply(strsplit(model$input[grep("dlabel",model$input)],"="),function(x)substr(x[2],1,nchar(x[2])-1))
    colnames(dfderived)=c("Mean Est","Median Est","Mean SE","StdDev Est","Minimum","Maximum")
  } else
    dfderived=NULL
    
  model$beta.summary=dfbeta
  model$real.summary=dfreal
  model$derived.summary=dfderived
} else
  model$simresults=NULL
return(model)
}


