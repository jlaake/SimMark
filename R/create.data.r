#' Dummy data creation for simulation
#'
#' For a specific capture-recapture model, create some dummy data for code in SimMark to
#' develop design data and input file for simulation with MARK.
#' 
#' @param model supported c-r model name (eg "CJS","multistrata")
#' @param nocc number of occasions
#' @param ngroups number of groups
#' @param nstates number of states in multistate model
#' @param groupname field name for the group variable; best to use something other than group which will already be in the data
#' @param time.intervals needs to be specified for robust models
#' @param ... additional arguments that can be passed to process.data
#' @return list of processed data set run through process.data
#' @author Jeff Laake
#' @export
create.data=function(model,nocc,ngroups,nstates=1,groupname="grp",time.intervals=NULL,...)
{
  if(!is.null(time.intervals))
    if(any(!time.intervals%in%c(0,1))) stop("\n time.intervals cannot be anything other than 0 or 1")
  model_def=setup.model(model,nocc)
  if(nstates==1)
    return(create.nonstate.data(model,nocc,ngroups,groupname,time.intervals=time.intervals,divisor=model_def$divisor,live=model_def$LD,...))
  else
    return(create.ms.data(model,nocc,ngroups,groupname,nstates,time.intervals=time.intervals,divisor=model_def$divisor,live=model_def$LD,...))
}
#' Dummy data creation for models without states
#'
# Function to create a dummy data set with specified number of occasions and number of groups
# group variable is named group. Could be expanded if wanted to introduce age into the model.
#' 
#' @param model supported c-r model name (eg "CJS","multistrata")
#' @param nocc number of occasions
#' @param ngroups number of groups
#' @param groupname field name for the group variable; best to use something other than group which will already be in the data
#' @param time.intervals needs to be specified for robust models
#' @param divisor if 2 then double the nocc to create the capture history
#' @param live defaults to FALSE, TRUE if live-dead include encounters
#' @param ... additional arguments that can be passed to process.data
#' @return processed data set list run through process.data
#' @author Jeff Laake
#' @export
  create.nonstate.data=function(model,nocc,ngroups,groupname,time.intervals,divisor,live=FALSE,...)
  {
    if(divisor==1)
    {
      ch=paste(rep("1",nocc),collapse="")
    } else
    {
      mat=diag(1,nocc,nocc)
      xmat=matrix(0,nocc,2*nocc)
      xmat[,seq(1,2*nocc,2)]=mat
      for(i in 1:nocc)
      {
        if(i==1)
          chmat=xmat+cbind(rep(0,nrow(xmat)),xmat[,1:(2*nocc-1)])
        else
          chmat=rbind(chmat,xmat+cbind(matrix(0,nrow=nrow(xmat),ncol=2*(i-1)+1),xmat[,1:(2*nocc-(2*(i-1)+1))]))
      }
      ch=apply(chmat,1,paste,collapse="")
      if(live) ch=c(ch,paste(rep(c(1,0),nocc),collapse=""))
    }
    simdata=data.frame(ch=rep(ch,ngroups),group=factor(1:ngroups))
    names(simdata)[2]=groupname
    if(ngroups>1)
      dp=process.data(simdata,model=model,groups=groupname,time.intervals=time.intervals,...)
    else
      dp=process.data(simdata,model=model,time.intervals=time.intervals,...)
    return(dp)
  }

#' Dummy data creation for models with states
#'
# Function to create a multistrata data set with specified number of occasions, number of groups and number of states
# group variable is named group. Could be expanded if wanted to introduce age into the model.
#' 
#' @param model supported c-r model name (eg "CJS","multistrata")
#' @param nocc number of occasions
#' @param ngroups number of groups
#' @param groupname field name for the group variable; best to use something other than group which will already be in the data
#' @param nstates number of states in multistate model
#' @param time.intervals needs to be specified for robust models
#' @param divisor if 2 then double the nocc to create the capture history
#' @param live defaults to FALSE, TRUE if live-dead include encounters
#' @param ... additional arguments that can be passed to process.data
#' @return processed data set list from process.data
#' @author Jeff Laake
#' @export
  create.ms.data=function(model,nocc,ngroups,groupname,nstates,time.intervals,divisor,live=FALSE,...)
{
  strata=LETTERS[1:nstates]
  if(divisor==1)
  {
    simdata=data.frame(ch=apply(matrix(rep(suppressWarnings(t(matrix(strata,ncol=nocc))),ngroups),ncol=nocc),1,paste,collapse=""),group=1:ngroups)
    simdata$group=factor(simdata$group)
    names(simdata)[2]=groupname
  }else
  {
    mat=diag(1,nocc,nocc)
    xmat=matrix(0,nocc,2*nocc)
    xmat[,seq(1,2*nocc,2)]=mat
    nr=nrow(xmat)*floor(nstates/nocc+1)
    xmat=xmat[rep(1:nrow(mat),nr),]
    for(i in 1:nocc)
    {
      if(i==1)
        chmat=xmat+cbind(rep(0,nrow(xmat)),xmat[,1:(2*nocc-1)])
      else
        chmat=rbind(chmat,xmat+cbind(matrix(0,nrow=nrow(xmat),ncol=2*(i-1)+1),xmat[,1:(2*nocc-(2*(i-1)+1))]))
    }
    for(i in seq(1,2*nocc,2))
      suppressWarnings(chmat[,i][chmat[,i]==1] <- strata[1:nstates])
    ch=apply(chmat,1,paste,collapse="")
    if(live)
      for(i in 1:nstates)
        if(live) ch=c(ch,paste(rep(c(strata[i],0),nocc),collapse=""))
    if(model%in%c("MSBarker","MSUncBarker","MSUnc2Barker"))
      ch=gsub("1","a",ch)
    simdata=data.frame(ch=rep(ch,ngroups),group=factor(1:ngroups))
    names(simdata)[2]=groupname
  }
  if(ngroups>1)
    dp=process.data(simdata,model=model,groups=groupname,time.intervals=time.intervals,...)
  else 
    dp=process.data(simdata,model=model,time.intervals=time.intervals,...)
  return(dp)
  }
  
