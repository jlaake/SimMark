#' Runs MARK.EXE to simulate data
#' 
#' Passes input file from model (\code{model$input}) to MARK, runs MARK
#' to create simulation data file.
#' 
#' 
#' @param model MARK model created by \code{\link{make.simmark.model}}
#' @param invisible if TRUE, execution of MARK.EXE is hidden from view
#' @param prefix base portion of filename with numeric value added for a series of model (eg simmark001,simmark002 etc)
#' @param threads number of cpus to use with mark.exe if positive or number of cpus to remain idle if negative
#' @param keep.input if TRUE, keeps input field in the model
#' @param simfile simulation binary filename
#' @param delete if TRUE, deletes input and output files
#' @return model: mark model object 
#' \code{output} and the extracted simulation results in \code{simresults} from the output file
#' onto list; see mark in RMark for a detailed description of many (but not all) values
#' \code{mark} object created here.
#' @author Jeff Laake
#' @export
#' @seealso \code{\link{make.simmark.model}},
#' \code{\link{simmark}}
#' @keywords model
run.simmark.model <-
function(model,invisible=FALSE,prefix="simmark",threads=-1,keep.input=FALSE,simfile,delete=FALSE)
{
# -----------------------------------------------------------------------------------------------------------------------
  os=R.Version()$os
  RunMark=TRUE
  basefile=paste(prefix,"001",sep="")
  i = 1
  while (file.exists(paste(basefile, ".out", sep = ""))) 
  {
      i = i + 1
      basefile = paste(prefix, formatC(as.integer(i), flag = "0",width=3),sep = "")
  }
  outfile = paste(basefile, ".out", sep = "")
  inputfile = paste(basefile, ".inp", sep = "")
#
# Write input file to temp file 
#
  writeLines(model$input,inputfile)
  # setup string for run
  if(invisible)
  {
    runstring=paste(" batch threads= ",threads," ",sep="")
    intern=TRUE
  } else
  {
    intern=FALSE
    runstring=paste(" threads= ",threads," ",sep="")
  }
  rterm=FALSE
  if(.Platform$GUI[1]%in%c("RTerm","X11","Tk","AQUA","unknown"))rterm=TRUE
# Windows operating system
  if(os=="mingw32")
  {
    markpath=getOption("RMark.markpath")
    if(is.null(markpath))
    {
      cat("mark.exe, mark32.exe or mark64.exe cannot be found. Add to system path or specify MarkPath object (e.g., MarkPath='C:/Programme/Mark'")
      return(NULL)
    }
    if(RunMark)
      if(rterm)
          status=system(paste(markpath, " i=",inputfile," o=", outfile,runstring,sep = ""),intern=intern,ignore.stderr=TRUE)
      else
          status=system(paste(markpath, " i=",inputfile," o=", outfile,runstring,sep = ""),intern=intern)
  } else
# Non Windows operating systems
  {
    if(!exists("MarkPath"))MarkPath=""
    if(RunMark)
      if(rterm)
         status=system(paste("mark i=",inputfile," o=", outfile, runstring,sep = ""),intern=intern,ignore.stderr=TRUE)
      else
         status=system(paste("mark i=",inputfile," o=", outfile, runstring,sep = ""),intern=intern)
  }
  if(file.exists("fort.0"))unlink("fort.0")
  #
  # Read in the output file
  #
  if(file.exists(outfile))
    out=readLines(outfile)
  else
    stop("\nOutput file does not exist. Was unable to run MARK\n")
#
# Check if MARK run was successful
#
  if(intern&!rterm)
  {
    if(any(grepl("STOP ERROR",status,ignore.case=FALSE,fixed=TRUE)))
    {
      cat("\n***Error encountered in MARK. Run not successful. Output shown below.***\n")
      errline=grepl("ERROR",out,ignore.case=FALSE,fixed=TRUE)
      stop(paste(out[errline],sep="\n"))
    }
  } else
  {
    if(any(grepl("ERROR",out,ignore.case=FALSE,fixed=TRUE)))
    {
      cat("\n***Error encountered in MARK. Run not successful. Output shown below.***\n")
      errline=grepl("ERROR",out,ignore.case=FALSE,fixed=TRUE)
      stop(paste(out[errline],sep="\n"))
    }
  }

  model$output=basefile
  model=summarize.simmark(model,simfile)
  if(!keep.input)model$input=NULL
  if(delete)
  {
    unlink(paste(model$output,".out",sep=""))
    unlink(paste(model$output,".inp",sep=""))
    unlink(simfile)
  }
 return(model)
}


