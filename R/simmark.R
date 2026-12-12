#' Interface to MARK for simulating data from capture-recapture models
#' 
#' Calls mark.exe to simulate data based on a specified capture-recapture model and
#' specified parameter formulas and other parameters.
#' 
#' The function simmark is a shell that calls 5 other functions in the following
#' order as needed: 1) process.data in RMark, 2)
#' make.design.data in RMark, 3) \code{\link{make.simmark.model}}, 4)
#' \code{\link{run.simmark.model}}, and 5) \code{\link{summarize.simmark}}. 
#' Functions 3 and 4 are modifications of the equivalent functions in RMark to 
#' handle the additional requirements for Proc Simulate in MARK to specify
#' 1. number of simulation replicates (numsims), 2. optional seed for random
#' number generation, 3. filename for binary file containing simulation results,
#' 4. simdata filename if simulated data are to be output without estimation, 
#' 5. releases which are numbers of animals per occasion used in simulation, 
#' 6. parameter values specified as beta for link function values or real for real parameter values.
#' 
#' Because the functions in the package are derivatives of RMark functions they follow the same pattern of model 
#' development which requires a data set which is used to generate the design data for the specific 
#' model and the design data are used with the parameter formulas to generate the design matrix. All of
#' the code to create the PIMs and design matrices and options in RMark are used in this package
#' because it uses the same code with some functions renamed. Eventually the functions here in SimMark 
#' will be merged into RMark.
#' 
#' Thus it is necessary to start off with data that fits the structure of the model (eg. correct values of 
#' capture history, number of occasions, group structure etc). For CJS type models a capture history with all 1's 
#' and specified number of occasions is sufficient and if there are groups, then a factor variable group is included 
#' and a capture history is given for each group. For multistate  models all of the states (specified with capital letters) must be present in the data. For models with a two character 
#' capture history creating the data is slightly more complicated but all of this is handled in the function \code{\link{create.data}}
#' and some additional functions.  
#' 
#' There are 2 different approaches you can take in using simmark: 
#' 
#' 1) specify the model, data (from create.data), formulas for the design matrix and simulation parameters to generate 
#' replicate data sets (numsims) which are then analyzed with the same model and design matrix in MARK and the parameter 
#' estimates (beta and real) are output to the binary file named with argument simfile and summarized in the element simresults 
#' in the model list returned from the function. 
#' 
#' 2) specify the model, data (from create.data), formulas for the design matrix and simulation parameters to generate 
#' replicate data sets (numsims) which are then output to the file specified by the argument simdata. These simulation
#' data sets can then be used in RMark with the same or different model and formulas/design matrix and any of the results 
#' extracted from the estimation run can be summarized to compute any value of interest (eg confidence interval coverage,etc)
#' analyzed. An example of this approach is given in \code{\link{SimtoRMark}} using the function \code{\link{readSimData}}.
#' 
#' One of the more confusing arguments to specify is releases. It can either be a constant,matrix or array. For closed capture 
#' models releases is the number in the population and can be a constant. For CJS type models, the releases is a matrix with rows being
#' occasions and columns for groups. CJS type models will only use nocc-1 values where nocc is the number of occasions.  
#' For models with strata (states), releases should be specified as an array with 3 dimensions (occasions,strata,groups). 
#' See \code{\link{SimMS}} for an example of the latter. You can always use the array format even if it is not required. As an example consider 
#' a Closed model with 5 occasions and 2 groups. If you used array(c(1000,0,0,0,0),dim=c(5,1,2)) you'll get 1000 released (the population size)
#' in each of the 2 groups. An example with different sizes of the groups could be array(c(1000,0,0,0,0,500,0,0,0,0),dim=c(5,1,2)).
#' 
#' Similarly, the argument marked is similar to releases. However, it must be specified as an array or matrix. If specified as an  array
#' the number of strata (states)=1.At this time there are no multi-state mark-resight models so the number of strata is fixed to 1. The 3 dimensions of the array are (occasions,strata=1,groups). 
#' For examples, marked=array(c(100,40,20),dim=c(nocc,nstates,ngroups)) where nocc is the number of sessions. Alternatively, it can be specified as a 
#' matrix with dimensions nocc and ngroups. It cannot be specified as a constant. The structure and dimensions of releases and marked must match
#' and the number of marked must be less than or equal to the number of releases for each value.

#' The parameters used to simulate the data can be specified as beta values (on link scale) or as real values. The latter only works
#' if the entire design matrix is an identity. Note that even though the design matrices for each parameter are identity matrices, when the are put 
#' together in single design matrix they are not always in the correct order for the full design matrix to be an identity. It will 
#' be easiest to specify beta values but you can use the functions \code{\link{logit_from_real}} and \code{\link{mlogit_from_real}} to 
#' convert real values to logit or mlogit values for use in beta. If you specify real values, the length of the vector of values must match the number of rows in the
#' design matrix for each parameter. If you specify beta values, the length of the vector of values must match the number of columns in the
#' design matrix for each parameter. In both cases they are assigned in order. You can check to make sure they are in the order you want by 
#' looking at beta.values or real.values in the returned value from simmark. See \code{\link{SimCJS}} for an example.
#' 
#' Numerous examples are provided in \code{\link{SimCJS}}, \code{\link{SimMS}},\code{\link{SimRobust}},\code{\link{SimOccupancy}},
#' \code{\link{SimOpenAbundance}}, \code{\link{SimClosedAbundance}}, and \code{\link{SimtoRMark}}with more to follow.
#' 
#' Notes:
#' 
#' 1) Examples may generate a fair number of files from RMark and SimMark. To cleanup, use cleanup(ask=FALSE) to 
#' remove mark files and cleanup(ask=FALSE,prefix="simmark") to delete SimMark files. Alternatively you can set delete=TRUE as argument in simmark
#' 2) Some of these arguments to the function have been carried over from RMark mark function out of ease and they may not necessarily be useful.
#' 
#' @param data Either the raw data which is a dataframe with at least one
#' column named ch (a character field containing the capture history) or a
#' processed dataframe
#' @param ddl Design data list which contains a list element for each parameter
#' type; if NULL it is created
#' @param begin.time Time of first capture(release) occasion
#' @param model.name Optional name for the model
#' @param model Type of c-r model (eg CJS, Burnham, Barker)
#' @param title Optional title for the MARK analysis output
#' @param model.parameters List of model parameter specifications
#' @param initial Optional vector of named or unnamed initial values for beta
#' parameters or previously run model object
#' @param design.parameters Specification of any grouping variables for design
#' data for each parameter
#' @param right if TRUE, any intervals created in design.parameters are closed
#' on the right and open on left and vice-versa if FALSE
#' @param groups Vector of names factor variables for creating groups
#' @param age.var Optional index in groups vector of a variable that represents age
#' @param initial.ages Optional vector of initial ages for each age level
#' @param age.unit Increment of age for each increment of time
#' @param time.intervals Intervals of time between the capture occasions
#' @param numsims number of simulations data sets to create
#' @param seed the seed for random number generation; default is 0 for random seed start
#' @param releases the number of releases for the simulation; see details below 
#' @param marked the number of marked animals in the population for the simulation of mark-resight models; see details below 
#' @param beta list with an element for each parameter containing a vector of values on the link scale; see details below
#' @param real list with an element for each parameter containing a vector of values on real scale; only works if design matrix is identity; see details below
#' @param param.link if not NULL, it is used as link for specified simulation parameters
#' @param nocc number of occasions for Nest model; either time.intervals or nocc must be specified for this model
#' @param simfile name of simulation results binary file
#' @param simdata if not NULL it should specify a data file where the numsims simulated data sets are stored; in this case simfile is not used because estimations and summary do not occur
#' @param invisible If TRUE, window for running MARK is hidden
#' @param mixtures number of mixtures for heterogeneity model or number of secondary samples for MultScaleOcc model
#' @param filename base filename for files created by MARK.EXE. Files are named
#' filename.*.
#' @param prefix base filename prefix for files created by MARK.EXE; for
#' example if prefix="SpeciesZ" files are named "SpeciesZnnn.*"
#' @param silent if TRUE, errors that are encountered are suppressed
#' @param options character string of options for Proc Estimate statement in
#' MARK .inp file
#' @param delete if TRUE the output files are deleted after the results are
#' extracted
#' @param chat value of chat used for profile intervals
#' @param mlogit0 if TRUE, any real parameter that is fixed to 0 and has an mlogit link will 
#' have its link changed to logit so it can be simplified
#' @param threads number of cpus to use with mark.exe if positive or number of cpus to remain idle if negative
#' @param hessian if TRUE specifies to MARK to use hessian rather than second partial matrix
#' @param accumulate if TRUE accumulate like data values into frequencies
#' @param allgroups Logical variable; if TRUE, all groups are created from
#' factors defined in \code{groups} even if there are no observations in the
#' group
#' @param strata.labels vector of single character values used in capture
#' history(ch) for ORDMS, CRDMS, RDMSOccRepro models; it can contain one more value beyond what is
#' in ch for an unobservable state except for RDMSOccRepro which is used to specify strata ordering (eg 0 not-occupied, 1 occupied no repro, 2 occupied with repro.
#' @param counts named list of numeric vectors (one group) or matrices (>1
#' group) containing counts for mark-resight models
#' @param wrap if TRUE, data lines are wrapped to be length 80; if length of a row is not a 
#'   problem set to FALSE and it will run faster	 
#' @param nodes number of integration nodes for individual random effects (min 15, max 505, default 101)
#' @param events vector of character events for Hidden Markov models
#' @param useddl if TRUE and no rows of ddl are missing (deleted) then it will use ddl in place of full.ddl that is created internally.
#' @param check.model if TRUE, code does an internal consistency check between PIMs and design data when making model.
#' @param default.fixed if TRUE, real parameters for which the design data have
#' been deleted are fixed to default values
#' @param icvalues numeric vector of individual covariate values for computation of real values
#' @param profile.int if TRUE will compute profile intervals for each real
#' parameter; or you can specify a vector of real parameter indices
#' @param input.links specifies set of link functions for parameters with non-simplified structure
#' @param default.fixed if TRUE, real parameters for which the design data have
#' been deleted are fixed to default values
#' @param parm.specific if TRUE, forces a link to be specified for each parameter
#' @param run if FALSE does not run model after creation 
#' @param delete if TRUE, deletes inp and out files after running
#' @param keep.input if TRUE keeps input field in model which is used in median_chat
#' @return model: a MARK object containing structure used to simulate the data (parmvals) and some output. 
#' If simdata argument is specified, no further results are provided but simulated data is in 
#' the specified file (default data.inp). If mark does the estimation then model contains the simulation results
#' for the beta and real values.
#' @author Jeff Laake
#' @import RMark
#' @export
#' @importFrom stats as.formula formula median model.matrix terms var
#' @importFrom utils read.delim write.table read.table
#' @importFrom graphics lines points
#' @importFrom stats coef glm

#' @seealso \code{\link{make.simmark.model}}, \code{\link{run.simmark.model}},
#' \code{process.data}
#' @keywords models
#' 
simmark <-
function(data,ddl=NULL,begin.time=1,model.name=NULL,model="CJS",title="",model.parameters=list(),initial=NULL,
design.parameters=list(), right=TRUE, groups = NULL, age.var = NULL, initial.ages = 0, age.unit = 1, time.intervals = NULL,
numsims=1,seed=0, releases=NULL,marked=NULL,beta=NULL,real=NULL,param.link=NULL,nocc=NULL,simfile="simresults.bin",simdata=NULL,
invisible=TRUE,mixtures=1,filename=NULL,prefix="marksim",default.fixed=TRUE,silent=FALSE,options=NULL,
delete=FALSE,profile.int=FALSE,chat=NULL,input.links=NULL,parm.specific=FALSE,mlogit0=TRUE,threads=-1,hessian=FALSE,accumulate=TRUE,
allgroups=FALSE,strata.labels=NULL,counts=NULL,icvalues=NULL,wrap=TRUE,events=NULL,nodes=101,useddl=FALSE,check.model=FALSE,run=TRUE,keep.input=FALSE)
{
# 
#  test to see if model is supported for simulation; will stop if not supported
#  
   if(!is.null(data$model))model=data$model
   dummy=setup.model(model,1,1)
   if(!dummy$simulate) stop(paste("\nSimulation is not supported for this model: ",model,"\n"))

# test to see if there are duplicate specifications in beta and real arguments and model.parameters
  if(!is.null(beta))
    if(any(table(names(beta))>1)) stop("duplicate parameters specified in list for beta")
  if(!is.null(real))
    if(any(table(names(real))>1)) stop("duplicate parameters specified in list for real")
  if(!is.null(model.parameters))
    if(any(table(names(model.parameters))>1)) stop("duplicate parameters specified in list for model.parameters")
#
# test to reject any time.interval values that aren't 0 or 1
   #
  if(!is.null(data$time.intervals)) time.intervals=data$time.intervals
  if(any(!time.intervals%in%c(0,1))) stop("\n time.intervals cannot be anything other than 0 or 1")
#
#  If the data haven't been processed (data$data is NULL) do it now with specified or default arguments
# 
simplify=TRUE
if(is.null(data$data))
{
   if(!is.null(ddl))
   {
      message("Warning: specification of ddl ignored, as data have not been processed\n")
      ddl=NULL
   }
   data.proc=process.data(data,begin.time=begin.time, model=model,mixtures=mixtures, 
                          groups = groups, age.var = age.var, initial.ages = initial.ages, 
                          age.unit = age.unit, time.intervals = time.intervals,nocc=nocc,
				                  allgroups=allgroups, strata.labels=strata.labels,counts=counts,events=events)
}   
else
   data.proc=data

#
# If the design data have not been constructed, do so now
#
if(is.null(ddl)) ddl=make.design.data(data.proc,design.parameters,right=right)
#
#  check to make sure all entered as lists
#
tryCatch(length(model.parameters), error = function(e) message("Make sure you have a tilde at the beginning of each formula\n"))
if(length(model.parameters)!=0)
	for(i in 1:length(model.parameters))
	{
		if(!is.list(model.parameters[[i]]))
			stop("\nEach parameter distribution must be specified as a list\n")
		if(is.language(model.parameters[[i]][[1]])&(is.null(names(model.parameters[[i]])) || names(model.parameters[[i]])[1]==""))
			message("Make sure you have an = between formula and tilde for formula\n")
	}
#
# Make the model with specified or default parameters
#
if(is.list(model.parameters))
{
  if(!is.null(simdata))
    model<-try(make.simmark.model(data.proc,title=title,parameters=model.parameters,
         ddl=ddl,initial=initial,numsims=numsims,seed=seed,releases=releases,marked=marked,
         beta=beta,real=real,param.link=param.link,
         simfile=NULL, simdata=simdata, call=match.call(),default.fixed=default.fixed,
         model.name=model.name,options=options,profile.int=profile.int,chat=chat,
  			 input.links=input.links,parm.specific=parm.specific,mlogit0=mlogit0,hessian=hessian,
			   accumulate=accumulate,icvalues=icvalues,wrap=wrap,nodes=nodes,useddl=useddl,
  			 check.model=check.model))
  else
    model<-try(make.simmark.model(data.proc,title=title,parameters=model.parameters,
         ddl=ddl,initial=initial,numsims=numsims,seed=seed,releases=releases,marked=marked,
         beta=beta,real=real,param.link=param.link,
         simfile=simfile, simdata=NULL, call=match.call(),default.fixed=default.fixed,
         model.name=model.name,options=options,profile.int=profile.int,chat=chat,
         input.links=input.links,parm.specific=parm.specific,mlogit0=mlogit0,hessian=hessian,
         accumulate=accumulate,icvalues=icvalues,wrap=wrap,nodes=nodes,useddl=useddl,
         check.model=check.model))
  
  if(inherits(model,"try-error"))
	{
	   stop("Misspecification of model or internal error in code")
	}
	else
     model$model.parameters=model.parameters
}
else
    stop("Model parameters must be specified as a list")
#
# Run model
#
if(run)
{
  if(silent)
    runmodel<-suppressMessages(run.simmark.model(model,invisible=invisible,threads=threads,ignore.stderr=silent,keep.input=keep.input,simfile=simfile,delete=delete))
  else
    runmodel<-run.simmark.model(model,invisible=invisible,threads=threads,ignore.stderr=silent,keep.input=keep.input,simfile=simfile,delete=delete)
  if(is.null(runmodel))
  {
    if(!silent)message("\n\n********Following model failed to run :",model$model.name,"**********\n\n")
    return(invisible())
  }
  runmodel$simfile=simfile
} else
  return(invisible)
return(runmodel)
}
