
#' Computes a single median chat and associated statistics
#' 
#' Computes estimated median chat value and related results and can plot fitted logistic regression
#' 
#' @param model MARK model created by \code{\link{make.simmark.model}}
#' @param ddl design data list but can be NULL
#' @param chat.range lower and upper values for range of chat values to simulate
#' @param npts number of true chat values to simulate within the chat.range 
#' @param nsample number of simulations at a specific true chat value
#' @param plot if TRUE plots observed and predicted values and conf interval for logistic regression
#' @param show if TRUE, show progress with simulations
#' @param lrdata logistic regression data if re-running with new points otherwise NULL
#' @param failures number of failures in previous run if running with new points
#' @param drop percentage of extreme values to drop on ends of data
#' @param debug if TRUE, gives intermediate results and saves some files; only needed for developer
#' @param ... any additional arguments are passed to simmark
#' @return list of results for median chat calculation including median chat estimate,lrmod the fitted logistic 
#' regression model,obs_prop which is the proportion of samples less than observed chat, lrdata which is the
#' data file for the logistic regression, vcv the variance-covariance matrix of the intercept and slope,
#' var_chat the variance of the estimated median chat, and ci the 95% inverse conf interval.
#' @author Jeff Laake
#' @export
compute_median_chat=function(model,ddl=NULL,chat.range=c(1,3),npts=10,nsample=10,plot=TRUE,show=TRUE,lrdata=NULL,failures=0,drop=0.5,debug=FALSE,...)
{
  dummy=setup.model(model$model,1,1)
  if(!dummy$chat)stop("This model is not supported for median chat calculation")
  beta.values=get_beta_values(model)
  releases=get_releases(model,abund=dummy$abundance,occupancy=dummy$occupancy,multistate=dummy$strata,LD=dummy$LD)
  if(any(releases=="STOP"))stop("Cannot construct median chat with this model")
  observed.chat=model$results$deviance/model$results$deviance.df
  rerun=FALSE
  if(is.null(lrdata)) 
    lrdata=data.frame(Truth=NULL,less=NULL)
  else
    rerun=TRUE
  if(show)cat(paste("\nSimulation progress\n",paste(rep("_",npts+2),collapse=""),"\n",sep=""))
  for(i in 1:(npts+2))
  {
    chat=chat.range[1]+(i-1)*(chat.range[2]-chat.range[1])/(npts+1)
    if(i==1)
    {
      test=simmark(model$data,ddl=ddl,releases=releases,beta=beta.values,model.parameters=model$model.parameters,
                   numsims=nsample,chat=chat,silent=TRUE,invisible=TRUE,keep.input=TRUE,...)
      if(is.null(test$simresults))
        stop(paste("Problem with simulation. Look at output file ",test$output,".out",sep=""))
      else
        if(!debug)
        {
           unlink(paste(test$output,".out",sep=""))
           unlink(paste(test$output,".inp",sep=""))
        }
    } else
    {
      test$input[1]=gsub(paste("chat = ",prev.chat,sep=""),paste("chat = ",chat,sep=""),test$input[1])
      test<-suppressMessages(run.simmark.model(test,invisible=TRUE,threads=-1,ignore.stderr=TRUE,keep.input=TRUE,simfile=test$simfile,delete=TRUE))
    }
    simchat=test$simresults[,"Deviance"]/test$simresults[,"df.dev"]
    if(debug)cat("\nTrue chat = ",chat,"\n Observed chats= ",simchat,"\n")
    failed=is.nan(simchat)|simchat<0|is.infinite(simchat)
    failures=failures+sum(failed)
    y=sum(as.numeric(simchat[!failed]<observed.chat))
    lrdata=rbind(lrdata,data.frame(y=y,n=nsample-sum(failed),Truth=chat))
    if(show)cat("*")
    prev.chat=chat
  }
  if(show)cat("\n")
  lrdata=lrdata[order(lrdata$Truth),]
  if(rerun)
  {
    cnt0=with(lrdata,length(y[y==0]))
    cnt10=with(lrdata,length(y[y==n]))
    remove=c(1:floor(cnt10*drop),c(length(lrdata$y)-(0:floor(cnt0*drop))))
    lrdata=lrdata[-remove,]
  }
  suppressWarnings(lrmod<-glm(cbind(y,n-y)~Truth,family="binomial",data=lrdata,maxit=100))
  lrcoef=coef(lrmod)
  obs_prop=lrdata$y/rep(nsample,length(lrdata$y))
  vcv=summary(lrmod)$cov.unscaled
  deriv=c(-1/lrcoef[2],lrcoef[1]/lrcoef[2]^2)
  var_chat=t(deriv)%*%vcv%*%deriv
  chat=-lrcoef[1]/lrcoef[2]
  cv_chat=sqrt(var_chat)/chat
  lowerci=(log(.975/.025)-lrcoef[1])/lrcoef[2]
  upperci=(log(.025/.975)-lrcoef[1])/lrcoef[2]
  inverse_estimate=c(chat,lowerci,upperci)
  if(plot)
  {
    lrmod$fitted.values=lrmod$fitted.values[order(lrdata$Truth)]
    plot(lrdata$Truth,lrmod$fitted.values,type="l", lwd = 2,
         xlab = "True chat", ylab="Prob(True chat<observed chat)",ylim=c(0,1),xlim=c(min(c(lrdata$Truth,inverse_estimate[2])),max(c(lrdata$Truth,inverse_estimate[3]))))
    points(lrdata$Truth,obs_prop,pch=19, cex = 1.2)
    lines(inverse_estimate[2:3],c(0.5,0.5))
    points(inverse_estimate[1],c(0.5),pch="x",cex=1.5)
  }
  if(show)cat("\n",failures," failures out of ",(npts+2)*nsample," trials\n")
  return(list(chat=chat,lrmod=lrmod,obs_prop=obs_prop,lrdata=lrdata,vcv=vcv,cv_chat=cv_chat,
              lowerci=lowerci,upperci=upperci,failures=failures))
}
#' Driver routine to compute a median chat and associated statistics
#' 
#' Uses compute_median_chat to develop an initial median chat estimate and then derive a 
#' a more precise estimate with a target cv based on results of initial estimate. It returns
#' associated statistics and can plot results.
#' 
#' @param model MARK model 
#' @param ddl design data list but can be NULL
#' @param lower lower value for range of chat values to simulate (must be 1 or greater)
#' @param upper upper value for range of chat values
#' @param sample if TRUE (default) it computes an initial estimate and then a final estimate with a refined range and target cv
#' @param targetcv desired cv for estimated median chat value; the final result will be approximate
#' @param nsample number of simulations at a specific true chat value for initial (sample=TRUE) or final (sample==FALSE)
#' @param npts number of true chat values to simulate within the chat.range for initial (sample=TRUE) or final (sample==FALSE)
#' @param adjustment if sample=TRUE and targetcv not achieved, further sample range of initial$chat*(1-adjustment) to initial$chat*(1+adjustment)
#' @param plot if TRUE plots observed and predicted values and conf interval for logistic regression
#' @param show if TRUE shows simulation progress
#' @param drop percentage of extreme values to drop on ends of data
#' @param debug if TRUE, gives intermediate results and saves some files; only needed for developer
#' @param ... any additional arguments are passed to simmark via compute_median_chat
#' @return list of results for median chat calculation including median chat estimate,lrmod the fitted logistic 
#' regression model,obs_prop which is the proportion of samples less than observed chat, lrdata which is the
#' data file for the logistic regression, vcv the variance-covariance matrix of the intercept and slope,
#' var_chat the variance of the estimated median chat, and ci the 95% inverse conf interval.
#' @author Jeff Laake
#' @export
#' @examples{ 
#' # compute median chat for the dipper data
#'data(dipper)
#'dp=process.data(dipper,groups="sex")
#'model=mark(dp,model.parameters=list(p=list(formula=~time)),delete=TRUE,invisible=TRUE,silent=TRUE)
#'chat_results1=median_chat(model,lower=1,upper=2,sample=TRUE,plot=TRUE)
#'chat_results1
#'# get the beta values and releases from the model and simulate data with a chat=2
#'beta.values=get_beta_values(model)
#'releases=get_releases(model)
#'test=simmark(dp,releases=releases,numsims=1,chat=2,invisible=TRUE,silent=TRUE,
#'             model.parameters=list(p=list(formula=~time)),
#'             beta=get_beta_values(model),simdata="data.inp",seed=42,delete=TRUE)
#'simdata=readSimData("data.inp",group.df=data.frame(sex=c("Female","Male")))
#'dp=process.data(simdata[[1]],groups="sex")
#'model=mark(dp,model.parameters=list(p=list(formula=~time)),delete=TRUE,invisible=TRUE,silent=TRUE)
#'chat_results2=median_chat(model,lower=1,upper=3,sample=TRUE,plot=TRUE)
#'chat_results2
#'unlink("data.inp")
#' }
median_chat=function(model,ddl=NULL,lower=1,upper=3,sample=TRUE,targetcv=0.05,nsample=10,npts=10,
                     adjustment=0.1,plot=TRUE,show=TRUE,drop=0.5,debug=FALSE,...)
{
  dummy=setup.model(model$model,1,1)
  if(!dummy$chat)stop("This model is not supported for median chat calculation")
  if(lower<1)
  {
    warning("\nlower argument value must be 1 or greater; setting to 1\n")
    lower=1
  }
  if(upper < lower)
  {
    warning("\nlower argument value must be greater than upper; setting to lower*1.5")
    upper=lower*1.5
  }
  if(model$results$deviance.df==0)stop("\ndeviance.df=0, cannot estimate chat\n")
  if(!sample)
  {
     initial=compute_median_chat(model,ddl=ddl,chat.range=c(lower,upper),npts=npts,nsample=nsample,plot=plot,show=show,debug=debug,...)
     if(show)cat("\nUsing initial as final = ",initial$chat," cv = ",initial$cv_chat,"\n")
     return(initial)
  } else
  {
    if(show)cat("\nComputing initial estimate\n")
    initial=compute_median_chat(model,ddl=ddl,chat.range=c(lower,upper),npts=npts,nsample=nsample,plot=plot,show=show,debug=debug,...)
    if(initial$cv_chat>targetcv) 
    {
       if(show)cat("\nInitial chat = ",initial$chat," cv = ",initial$cv_chat,"\n")
       lrcoef=coef(initial$lrmod)
       if(adjustment <=0 | adjustment>=1) stop("adjustment value should be >0 and <1")
       lowerbnd=initial$chat*(1-adjustment)
       upperbnd=initial$chat*(1+adjustment)
       if(show)cat("\nComputing final estimate with specified precision\n")
       results=compute_median_chat(model,ddl=ddl,chat.range=c(lowerbnd,upperbnd),npts=npts,nsample=nsample,plot=plot,show=show,lrdata=initial$lrdata,failures=initial$failures,drop=drop,...)
       if(show)cat("\nFinal chat = ",results$chat," cv = ",results$cv_chat,"\n")
       return(results)
    } else
    {
      if(show)cat("\nUsing initial as final = ",initial$chat," cv = ",initial$cv_chat,"\n")
      return(initial)
    }
  }
}
#' Get list of beta values from a model
#' 
#' Extracts list of beta values from a model where each list element is for one type of parameter (eg Phi,p)
#' 
#' @param model MARK model 
#' @return list of beta values from a model to specify for simulation
#' @author Jeff Laake
#' @export
get_beta_values=function(model)
{
  pnames=sapply(strsplit(rownames(model$results$beta),":"),function(x) x[1])
  beta.values=split(model$results$beta$estimate,pnames)
  return(beta.values)
}


    





