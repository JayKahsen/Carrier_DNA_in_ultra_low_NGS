################################################################################
#source(file.path(dirname(wd), "helperJ.R"))
library(stringr)
library(tidyverse)
library(readxl)



#cName
#df$cName <- apply(df[,c('Exp','PCR','Enz','Temp',)], 1, paste0, collapse = ".")
#sessionInfo()
#qOrder(index_table,'cName')
#mutate(FP = factor(FP, levels = FP_order))
################################################################################
#s=paste0("dollarDV=c('df$",paste0(cdv,collapse="','df$"),"')")
#eval(parse(t=s))
#s=paste0("df$cName[rowCount]=paste0(",paste0(dollarDV,collapse='[rowCount],'),"[rowCount])")
#eval(parse(t=s))
################################################################################
#cdf$Temp = factor(cdf$Temp, levels = c('55C','45C')
#<- tidyr::gather(mds_data, key = "Variable", value = "Value", -Temp, -PCR, -Exp)
#################################################################################
################################################################################
# removes row names, adds meta data, adjusts data frame
################################################################################
xPlode_sample_name <- function(df) {
  df=df %>%
    as.data.frame() %>%
    rownames_to_column(var='sample_name')%>%
    left_join(meta)%>%
    select(any_of(meta_names),everything())%>%
    ungroup()
}

################################################################################
# adds row names,removes meta data
################################################################################
imPlode_sample_name <- function(df) {
  df %>%
    as.data.frame() %>%
    column_to_rownames(var='sample_name')%>%
    select(-any_of(meta_names))
}

################################################################################
# creates output folders and assigns output_data/output_plot in the caller
################################################################################
set_output <- function(subfolder = NULL) {
  # Example: set_output(script_title)

  base_data <- "output_data"
  base_plot <- "output_plot"

  output_data <- if (is.null(subfolder)) {
    paste0(base_data, "/")
  } else {
    paste0(file.path(base_data, subfolder), "/")
  }

  output_plot <- if (is.null(subfolder)) {
    paste0(base_plot, "/")
  } else {
    paste0(file.path(base_plot, subfolder), "/")
  }

  dir.create(output_data, recursive = TRUE, showWarnings = FALSE)
  dir.create(output_plot, recursive = TRUE, showWarnings = FALSE)

  assign("output_data", output_data, envir = parent.frame())
  assign("output_plot", output_plot, envir = parent.frame())
}

################################################################################
# writes a readable Excel export with centered cells, frozen headers, filters,
# and automatic column widths
################################################################################
write_formatted_xlsx <- function(df, file_path, sheet_name = "data") {
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, sheetName = sheet_name)
  openxlsx::writeData(wb, sheet = sheet_name, x = df, withFilter = TRUE)
  openxlsx::freezePane(wb, sheet = sheet_name, firstRow = TRUE)

  header_style <- openxlsx::createStyle(
    textDecoration = "bold",
    halign = "center",
    valign = "center"
  )

  body_style <- openxlsx::createStyle(
    halign = "center",
    valign = "center"
  )

  openxlsx::addStyle(
    wb,
    sheet = sheet_name,
    style = header_style,
    rows = 1,
    cols = seq_len(ncol(df)),
    gridExpand = TRUE,
    stack = TRUE
  )

  if (nrow(df) > 0) {
    openxlsx::addStyle(
      wb,
      sheet = sheet_name,
      style = body_style,
      rows = 2:(nrow(df) + 1),
      cols = seq_len(ncol(df)),
      gridExpand = TRUE,
      stack = TRUE
    )
  }

  openxlsx::setColWidths(wb, sheet = sheet_name, cols = seq_len(ncol(df)), widths = "auto")
  openxlsx::saveWorkbook(wb, file = file_path, overwrite = TRUE)
}

################################################################################
################################################################################
get_last_var <- function() {
  # Check the calling environment first
  env <- parent.frame()
  objects <- ls(envir = env)
  vars <- objects[sapply(objects, function(x) !is.function(get(x, envir = env)))]
  
  # Check if there are any variables
  if (length(vars) > 0) {
    last_var_name <- tail(vars, 1)
    return(last_var_name)
  } else {
    # If no variables found, check the global environment
    env <- .GlobalEnv
    objects <- ls(envir = env)
    vars <- objects[sapply(objects, function(x) !is.function(get(x, envir = env)))]
    
    if (length(vars) > 0) {
      last_var_name <- tail(vars, 1)
      return(last_var_name)
    } else {
      cat("No variables found in the global environment.\n")
      return(NULL)  # Return NULL if no variables are found
    }
  }
}
#get_last_var()
##################################################################################
# dataframe,vector of column names to be factorized levels will be in same order
#
qMatrix=function(df,x,y,d,f='mean'){
  df=df
  ux=unique(df[,x])
  uy=unique(df[,y])
  m=matrix(0,length(uy),length(ux))
  row.names(m)=uy
  colnames(m)=ux
  s=paste0("ag=aggregate(",d,"~",x,"+",y,",data=df,",f,")")
  print(s)
  eval(parse(t=s))
  for (c in ux){
    for(r in uy){
      m[r,c]=ag[ag[,y]==r & ag[,x]==c,d]
      
    }}
  m
}
######### Factorize a df ####################################
################################################################################
# dataframe,vector of column names to be factorized levels will be in same order
#
qFactordf=function(df,factors){
  for(f in factors){
    s=paste0("df$",f,"=factor(df$",f,",levels=unique(df$",f,"))")
    eval(parse(t=s))
  }
  df
}
################################################################################
######### simple aggregate will add more cName, factorize ####################################
################################################################################
# dataframe,named vector or list?
#qAg=function(df='df',iv='iv',dv='dv',fun='mean'){

sAg=function(df,values,categories,fn="mean"){
  #df=df;av=values;avs=categories;fn=fn;
  s=paste0("aggregate(cbind(",paste(values,collapse=","),")~",paste(categories,collapse="+"),",data=df,",fn,")")
  print(s)
  eval(parse(t=s))
  
  
}

################################################################################
######### quick aggregate will add more cName, factorize ####################################
################################################################################
# dataframe,named vector or list?
#qAg=function(df='df',iv='iv',dv='dv',fun='mean'){

qAg=function(df,av,avs,fn="mean"){
  df='df';av='av';avs='avs';fn='fn'
  df=df;av=av;avs=avs;fn=fn
  s=paste0("aGdf=aggregate(cbind(",paste(av,collapse=","),")~",paste(avs,collapse="+"),",data=df,",fn,")")
  print(s)
  eval(parse(t=s))
  for(d in dv){
    s=paste0("aGdf$",d,"=as.character(aGdf$",d,")")
    eval(parse(t=s))
  }
  
  for (r in 1:nrow(aGdf)){
    aGdf$cNames[r]=paste(aGdf[r,1:length(dv)],collapse=".")
    aGdf$Jitx[r]=1-(jitter(1,30))
    aGdf$Jity[r]=1-(jitter(1,30))
  }
  dv=c(dv,"cNames")
  aGdf=qFactordf(aGdf,dv)
  aGdf
}
################################################################################
#log 2
# natural_log((count+1)/(geometric_mean (count+1)))
################################################################################
qLog2=function(x,s='off'){
  if(s=='on'){print('qLog2 vector');print(x)}
  
  #Test for negatives
  if (any(x < 0)) {
    stop("Data frame contains negative values. CLR transformation requires non-negative values.")
  }
  if(sum(x)==0){return(NA)}
  log_base_2=log2(x/mean(x[x > 0]))
  
  # print(paste('mean(x)',mean(x)))
  print(paste('mean(x[x > 0]))',mean(x[x > 0])))
  print(paste('log_base_2=log2(x/mean(x[x > 0]))',log_base_2=log2(x/mean(x[x > 0]))))
  
  return(log_base_2)
  if(sum(x)==0){return(NAN)}
}
################################################################################
################################################################################
#centered log transformation
# natural_log((count+1)/(geometric_mean (count+1)))
################################################################################
# ignores zeros
qRCLR=function(x,s='off'){
  if(s=='on'){print('qCLR vector');print(x)}
  
  #Test for negatives
  if (any(x < 0)) {
    stop("Data frame contains negative values. CLR transformation requires non-negative values.")
  }
  centered_log=x
  centered_log[centered_log>0] <- log(x[x>0]) - mean(log(x[x>0]))
  return(centered_log)
  
}
################################################################################
# ignores zeros
qCLR=function(x,s='off'){
  if(s=='on'){print('qCLR vector');print(x)}
  
  #Test for negatives
  if (any(x < 0)) {
    stop("Data frame contains negative values. CLR transformation requires non-negative values.")
  }
  centered_log=x
  centered_log[centered_log>0] <- log(x[x>0]) - mean(log(x[x>0]))
  return(centered_log)
  
}

################################################################################
################################################################################
# PermANOVA Test
# perm_ANOVA_p=qPermANOVA(.,sample_name,FP,ASV,counts,s='on',r='p')
################################################################################
qPermANOVA <- function(df, row_names, grouping, features, values, r = 'p', s = 'off') {
  
  if (s == 'on') {
    print('PermANOVA row_names')
    print(row_names)
    print('PermANOVA grouping')
    print(grouping)
    print('PermANOVA features')
    print(features)
    print('PermANOVA values')
    print(values)
  }
  
  raw_df <- df
  
  df <- as.data.frame(cbind(row_names, grouping, features, values))
  colnames(df) <- c('row_name', 'grp', 'feature', 'value')
  
  pre_matrix <- df %>%
    pivot_wider(names_from = feature, values_from = value)
  
  distance_matrix <- pre_matrix %>%
    select(-grp) %>%
    mutate_at(-1, as.numeric) %>%
    column_to_rownames(var = 'row_name')
  
  tryCatch({
    result <- adonis2(distance_matrix ~ pre_matrix$grp, permutations = 999)
    if (r == 'p') {
      return(result$Pr[1])
    }
    if (r == 'R2') {
      return(result$R2[1])
    }
    if (r == 'Df') {
      return(result$Df[1])
    }
  }, error = function(e) {
    if(s=='on'){print(paste("Error:", e$message))}
    return(NA)
  })
}

################################################################################
#########return factorized and leveled data frame of given vector column names ####################################
################################################################################
# dataframe,named vector or list?
qLeveldf=function(x,y){
  df=x
  dv=y
  for(d in dv){
    s=paste0("df$",d,"=factor(df$",d,",levels=unique(df$",d,"))")
    print(s)
    eval(parse(t=s))
  }
  df
}
################################################################################
################################################################################
#  for(f in 1:length(l)){assign(names(l[f]),unlist(l[f]))}
#qw[order(qw$Time,qw$Temp),]




dss2df <- function(dss) {data.frame(width=width(dss), seq=as.character(dss), names=names(dss))}
ev=function(x){eval(parse(text=x))}

pasteP=function(x){paste(x,collapse="+")}
pasteC=function(x){paste(x,collapse=",")}
pasteQ=function(x){noquote(paste0(x))} 
nQ=function(x){noquote(x)} 
pasteQC=function(x){noquote(paste(x,collapse=","))}
evP=function(x){eval(parse(text=paste0(x)))}


# Create a data frame of naming elements from a named list of vectors to make each row a unique name
#pasteP=function(x){paste(x,collapse="+")}
nameDF=function(x){
  df=expand.grid(x)
  # df=data.frame(df)
  dN=colnames(df)
  names(dN)=dN
  for (d in colnames(df)){
    # eval(parse(text=noquote(paste0("df$",d,"=as.factor(df$",d,")"))))
    #eval(parse(text=noquote(paste0("levels(df$",d,")=",dv))))
    dN[d]=paste0("df$",d)
    print(d)
  }
  s=paste0("df=df[order(",nQ(pasteC(dN)),"),]")
  eval(parse(text=pasteQ(s)))
  for (d in dN){
    eval(parse(text=noquote(paste0(d,"=as.character(",d,")"))))
  }
  df=as.data.frame(df)
  row.names(df)= 1:nrow(df)
  df
}
################################################################################
# make a factor and add levels
# input dataframe
# input vector (name= df$name) of ordered levels
################################################################################
# dataframe,'vector name',order vector 
qFactor=function(x,y,z){
  df=x
  eval(parse(text=paste0("df$",y,"=factor(df$",y,",levels=z)")))
  df
}
################################################################################
################################################################################
# make a factor and add levels
# input dataframe
# input vector (name= df$name) of ordered levels
################################################################################
# dataframe,named vector or list?
qLevel=function(df,levelVector,vectorName){
  #for(n in 1:length(nL)){assign(names(nL[n]),unlist(nL[n]))}
  df=df
  lv=levelVector
  vn=vectorName
  eval(parse(text=paste0("df$",vn,"=as.factor(df$",vn,")")))
  eval(parse(text=paste0("df$",vn,"=factor(df$",vn,",levels=",lv,")")))
}
################################################################################
############################## reorder ####################################
# dataframe,ordering vector
qOrder=function(df,columns){
  
  #yv=y
  # names(yv)=yv
  # for (c in columns){
  #   eval(parse(text=paste0("df$",c,"=as.factor(df$",c,")")))
  #   eval(parse(text=paste0("df$",c,"=factor(df$",c,",levels=",c,")")))
  # }
  if(length(columns)>1){
    for (c in columns){
      s=paste0("df=df[order(",(pasteC(c)),"),]")
      eval(parse(t=pasteQ(s)))
    }}else{  
      s=paste0("df=df[order(df$",columns,"),]")
      eval(parse(t=s))}
  df
}
################################################################################
#combineClm ####################################
# df, named List of vector columns. at least 2 
# first is what will be combined
# the rest identify the original columns 
# all vectors must be in alignment
#cNames="your vectors"
#yourVectors="column names to be combined under vector name"
#cNames=c("prReads","prNames")
#s=paste0("cList=list(",pasteC(cNames),")")
#(eval(parse(text=s)))
#names(cList)=cNames
#cdf=combineClm(df,cList)

#bRead=prPosBaseName
#fPRname=as.character(prPosBaseNamedf$Var1)
#position=as.character(prPosBaseNamedf$Var2)
#base=as.character(prPosBaseNamedf$Var3)
#cNames=c('bRead','prPosBaseName','fPRname','position','base')
#s=paste0("cList=list(",pasteC(cNames),")")
#(eval(parse(text=s)))
#names(cList)=cNames
#cdf=combineClm(df,cList)
############################## combineCol ####################################
combineClm=function(df,cList){
  
  
  
  
  #       "m13","n14","o15","p16","q17","r18","s19","t20","u21","v22","w23",
  #      "x24","y25","z26","aa27","bb28","cc29","dd30","ee31")
  cList
  unlist(cList[2])
  for(w in 1:length(cList)){assign(names(cList[w]),unlist(cList[w]))}
  increaseBy=length(unlist(cList[1]))
  
  for(z in names(cList)){
    s=paste0("df$",z,"=NA")
    print(s)
    eval(parse(text=s))
  }
  
  mLength=increaseBy+length(cList)
  abc=paste0("a",1:mLength)
  abc=paste0("a",1:increaseBy)
  s=paste0(paste0(abc,collapse="="),"=df")
  eval(parse(t=s))
  
  #abc=c("a1,a2,...
  
  #a1=a2=...=df
  
  
  
  #### first vector set to specific columns
  for (v in 1:increaseBy) {
    w=unlist(cList[1])
    s=paste0(abc[v],"[,names(cList[1])]=df[,w[v]]")
    print(s)
    print(names(cList[1]))
    print(w[v])
    eval(parse(t=s))
  }
  #### other vectors set to first vector
  wVector=vector(length=nrow(df))
  for(u in 2:length(cList)){
    w=unlist(cList[u])
    for (v in 1:increaseBy) {
      wVector[]=w[v]
      s= paste0(abc[v],"$",names(cList[u]),"=wVector")
      print(s)
      eval(parse(t=s))
    }}
  
  #combine rows
  
  nR=(nrow(df)-1)*increaseBy
  for(q in 1:increaseBy){
    iR=nR+q
    s=paste0(abc[q],"$rn=seq(q,iR,increaseBy)")
    print(s)
    eval(parse(t=s))
    s=paste0("row.names(",abc[q],")=seq(q,iR,increaseBy)")
    print(s)
    eval(parse(t=s))}
  
  s=paste0("df=rbind(",pasteC(abc[1:increaseBy]),")")
  print(s)
  eval(parse(t=s))
  df
}
###############################################################################

qPrint <- function(var = NULL) {
  # Get the name of the variable from the environment if not provided
  if (is.null(var)) {
    env <- parent.frame()
    objects <- ls(envir = env)
    vars <- objects[sapply(objects, function(x) !is.function(get(x, envir = env)))]
    
    # Check if there are any variables
    if (length(vars) > 0) {
      last_var_name <- tail(vars, 1)
      var_name=last_var_name
      var=get(var_name, envir = env)
    } else {
      # If no variables found, check the global environment
      env <- .GlobalEnv
      objects <- ls(envir = env)
      vars <- objects[sapply(objects, function(x) !is.function(get(x, envir = env)))]
      
      if (length(vars) > 0) {
        last_var_name <- tail(vars, 1)
        var_name=last_var_name
        var=get(var_name, envir = env)
      } else {
        cat("No variables found in the global environment.\n")
        return(NULL)  # Return NULL if no variables are found
      }
    }
  }else{
    var_name <- deparse(substitute(var))
  }
  
  # Convert the variable to a string, handling vectors appropriately
  if (is.vector(var)) {
    value_str <- paste(var, collapse = ", ")
  } else {
    value_str <- toString(var)
  }
  
  # Remove slashes from the string
  value_str <- gsub("/", "", value_str)
  
  # Create the output string
  output_string <- sprintf('%s = %s', var_name, value_str)
  
  # Print the output
  library(crayon)
  cat(bgGreen$black$bold(paste0('\n\t', output_string, '\t\n')))
  
  
}

#qPrint()  # Prints the last variable in the calling environment
################################################################################
# Define the tPrint function
tPrint <- function(message='') {
  library(crayon)
  # Get the current system time
  current_time <- Sys.time()
  
  # Print the message followed by the current time
  cat(bgBlue$black$bold(paste0(message, " at ", format(current_time, "%Y-%m-%d %H:%M:%S")), "\n"))
}
#black,red,green,yellow,blue,magenta,cyan,white
# Example usage
tPrint("start")

################################################################################
# functions useful for building graphs
#
one_sample_hist <- function(x, mu, xlab='', ylab='Frequency', main='',
                            col='skyblue', border='navy', ...) {
  hist(x, xlab=xlab, ylab=ylab, col=col,las=1, border=border, main=main)
  
  # add a line at the sample mean
  abline(v=mean(x), lwd=2, lty=2, col='navy')
  
  # add a line at the hypothetical mean
  if(!missing(mu)) {
    abline(v=mu, lwd=4, col='orangered')
    
    t_results = t.test(x, mu=mu)
    
    # round the p-value to 3 places
    pval = round(t_results$p.value, 3)
    
    # draw some text on the graph
    text(par('usr')[1]*1.1, par('usr')[4]*.85,
         paste0('p=', pval), cex=1.5, col='gray30')
  }
  
  return(t_results)
}


.jitr = function(x, len=length(x), r=0.35) {
  x + runif(len, -r, r)
}

.add_points = function(x, y, jitr_x=.2, pch=19, ...) {
  points(.jitr(x, length(y), r=.2), y, pch=pch, ...)
}


barplot_with_scatter = function(y, xlab='', ylab='',
                                col='gray30', border=col, border_only=TRUE, pt.col=adjustcolor(col,.75),
                                ebar.col = pt.col,
                                ebar.lwd=2, pch=16, jitr_x, ebar.code=0, draw_mean=FALSE, data, ylim, ...) {
  
  if(inherits(y, 'formula')) {
    by_cond <- aggregate(y, list, data=data)
    if(dim(by_cond)[2L] > 2) {
      stop('Function only supports one X variable at present')
    }
    
    m <- do.call(cbind, by_cond[,ncol(by_cond)])
    colnames(m) = by_cond[,1]
    if(missing(xlab)) xlab <- attr(terms(y), 'term.labels')
    if(missing(ylab)) ylab <- colnames(model.frame(y, data=data))[1]
    
    y <- m
  }
  
  y <- as.matrix(y)
  
  if(missing(ylim)) {
    lim <- range(c(0, pretty(c(y))))
  } else {
    lim = ylim
  }
  
  msem = t(apply(y, 2, mean_se))
  
  bar.col = col
  if(border_only) {
    bar.col = NA
  }
  
  xp=barplot(msem[,1], las=1,
             ylim=lim,
             col=bar.col, border=border,
             ylab=ylab, names.arg=colnames(y),
             xlab=xlab, ...)
  
  if(missing(jitr_x)) {
    jitr_x = diff(xp[1:2])/3
  }
  
  pt.col = rep_len(pt.col, nrow(msem))
  pch = rep_len(pch, nrow(msem))
  
  for(ii in 1:nrow(msem)) {
    .add_points(xp[ii], y[,ii],
                col=pt.col[ii], pch=pch[ii], jitr_x=jitr_x)
    
    if(draw_mean) lines(xp[ii] + c(-jitr_x, jitr_x),
                        rep(msem[ii,1], 2), col=col[ii], lwd=ebar.lwd)
  }
  
  .error_bars(xp, msem, lwd=ebar.lwd, col=ebar.col, code=ebar.code)
}

# plot.two_groups = function(data, line.col='gray30', mean.col='dodgerblue3') {
#   means = colMeans(data)
#   sems = apply(data, 2, standard_error)
#
#   x = barplot(means, ylim=c(0,1.1*max(data)), las=1, border=line.col, col=NA)
#   apply(data, 1, lines, col=line.col, x=x)
#   lines(x, means, col=mean.col, lwd=3)
#   error_bars(x, means, sems, col=mean.col, lwd=3)
# }

## Making error bars from x, y, and a measure of error
.error_bars = function (x, y = NULL, err = NULL, length = 0.05, type = "n",
                        col = "black", pt.col = col, code = 0, ...) {
  if (is.null(y)) {
    if (is.matrix(x)) {
      y <- x[, 1]
      err <- x[, 2]
    }
    else {
      y <- x
    }
    x <- seq_along(y)
  }
  
  if (is.matrix(y)) {
    err <- y[, 2]
    y <- y[, 1]
  }
  
  if (is.null(err)) {
    err <- y
    y <- x
    x <- seq_along(y)
  }
  .ebars.y(x, y, err, length, code = code, col = col, ...)
  points(x, y, type = type, col = pt.col, ...)
}

.ebars.x = function(x, y, sem, length = 0.05, code=3, ...) {
  arrows(x - sem, y, x + sem, y, angle = 90, code = code, length = length, ...)
}

.ebars.y = function(x, y, sem, length = 0.05, code = 3, ...) {
  # if (up) {
  arrows(x0 = x, y0 = as.numeric(y-sem), y1 = as.numeric(y + sem), angle = 90, code = code, length = length, ...)
  # }
  # if (down) {
  # arrows(x0 = x, y0 = as.numeric(y), y1 = as.numeric(y - sem), angle = 90, code = code, length = length, ...)
  # }
}

panel.fixed <- function(x,y, method='pearson', ...) {
  
  .cor = cor.test(x,y, method=method)
  .col = 'gray60'
  if(.cor$p.value < 0.05) {
    .col = ifelse(.cor$estimate > 0, 'palevioletred', 'dodgerblue3')
  }
  
  legend('center', legend=sprintf('%+.2f',.cor$estimate), adj = (.3),
         bty='n',  text.col=.col)
}
################################################################################
panel.cor <- function(x,y, method='pearson', ...) {
  
  .cor = cor.test(x,y, method=method)
  .col = 'gray60'
  if(.cor$p.value < 0.05) {
    .col = ifelse(.cor$estimate > 0, 'palevioletred', 'dodgerblue3')
  }
  
  legend('center', legend=sprintf('%+.2f',.cor$estimate), adj = (.3),
         bty='n', cex=max(.5, .cor$estimate*4), text.col=.col)
}
##############################################################################
.se = function(x, na.rm=TRUE, do_round=FALSE) {
  v = sqrt(var(x, na.rm = na.rm)/ sum(!is.na(x)))
  
  if(do_round) {
    if(v > 1) {
      v = round(v, 1)
    } else {
      v = round(v, abs(floor(log10(v))-1))
    }
  }
  
  return (v)
}

se = .se


points.jitter <- function(x, y, ..., shake=0.35) {
  x = rep(x, length(y))
  x = x + runif(length(x), -shake, shake)
  
  points(x,y, ...)
}



draw.error_bars <- function (x, y = NULL, sem = NULL, col='black', length = 0.05, type = "n",
                             pt.col = col, code = 3, direction='y', ...)
{
  
  if(missing(x) && is.null(y)) {
    stop('One of x or y must be provided')
  }
  
  if(is.data.frame(y)) {
    y = as.matrix(y)
  }
  
  if(missing(x)) {
    x <- if(is.matrix(y)) {
      1:nrow(y)} else {
        seq_along(y)
      }
  }
  
  if (is.null(y)) {
    if (is.matrix(x)) {
      y <- x[, 1]
      sem <- x[, 2]
    }
    else {
      y <- x
    }
    x <- seq_along(y)
  }
  if (is.matrix(y)) {
    sem <- y[, 2]
    y <- y[, 1]
  }
  if (is.null(sem)) {
    sem <- y
    y <- x
    x <- seq_along(y)
  }
  
  
  if(direction=='y') {
    .ebars.y(x, y, sem, length, code = code, col = col, ...)
  } else {
    .ebars.x(x,y,sem,length,code,col=col, ...)
  }
  points(x, y, type = type, col = pt.col, ...)
}


mean_se = function(x, na.rm=TRUE) {
  c('mean'=mean(x, na.rm=na.rm), 'SE'=.se(x, na.rm))
}


describe <- function(x, na.rm=TRUE, do_round=TRUE) {
  msd <- mean_sd(x, na.rm)
  
  c('N' = sum(!is.na(x)), msd, 'SE'=.se(x, na.rm=na.rm, do_round = do_round), 'isNA'=sum(is.na(x)),
    'min' = min(x, na.rm=na.rm),
    'mid' = median(x, na.rm=na.rm),
    'max' = max(x, na.rm=na.rm)
  )
}

mean_sd = function(x, na.rm=TRUE) {
  v = c('mean'=mean(x, na.rm=na.rm), 'SD'=sd(x, na.rm))
  
  if(!is.na(v[2]) && v[2] > 1) {
    v = round(v, 1)
  }
  
  return(v)
}


panel.viobox <- function(..., col='transparent', box.ratio) {
  panel.violin(..., col=col, varwidth = F, box.ratio = box.ratio)
  panel.bwplot(..., fill=NULL, box.ratio = .1)
}


panel.mse_plot <- function (x, y,
                            pch = if (is.null(groups)) dot.symbol$pch else sup.symbol$pch,
                            col = if (is.null(groups)) dot.symbol$col else sup.symbol$col,
                            lty = dot.line$lty, lwd = dot.line$lwd, col.line = dot.line$col,
                            groups = NULL, subscripts, pt.alpha = 1, ...)
{
  dot.line <- trellis.par.get("dot.line")
  dot.symbol <- trellis.par.get("dot.symbol")
  sup.symbol <- trellis.par.get("superpose.symbol")
  
  panel.xyplot(jitter(as.numeric(x)), y, subscripts=subscripts,
               groups=groups, col=col, pch=pch, lwd=lwd, ...)
  
  x <- as.numeric(x)
  y <- as.numeric(y)
  
  # remove missing values
  ind = ! (is.na(x) | is.na(y))
  x = x[ind]
  y = y[ind]
  
  
  #
  ux = as.numeric(sort(unique(x)))
  rx <- mean(diff(sort(ux)))
  #
  m = tapply(y[order(x)], sort(x), FUN = mean)
  se = tapply(y[order(x)], sort(x), FUN = .se)
  
  # assign('vals', list(
  #   'u'=ux, 'r'=rx, 'm'=m, 'x'=x, 'y'=y, 's'=subscripts
  # ), envir = globalenv())
  #
  #   print(ux)
  #   print(x)
  # print(subscripts)
  
  lsegments(
    x0 = ux-.2*rx,x1=ux+.2*rx,
    y0 = m, y1 = m,
    lwd=3, col=adjustcolor(col, alpha.f=100)
  )
  
  col = rep(col, length=length(m))
  
  mapply(
    function(.x, .y, .se, .col) {
      lpolygon(border = NA,
               x = c(.x-.1*rx, .x+.1*rx, .x+.1*rx, .x-.1*rx),
               y = c(.y-.se, .y-.se, .y+.se, .y+.se),
               col=adjustcolor(.col,alpha.f = 100), alpha=.2)
    }, ux, m, se, col)
  
}
panel.mse_dotplot <- panel.mse_plot

panel.se <- function(x, y, col=plot.line$col, line.col=col, pch=plot.symbol$pch, alpha.se=.25, ...) {
  v <- list(...)
  if('groups' %in% names(v)) {
    plot.line = trellis.par.get('superpose.line')
    plot.symbol = trellis.par.get('superpose.symbol')
    return(
      panel.superpose(x, y, v$subscripts, v$groups,
                      panel.groups=panel.se,
                      col=col, line.col=line.col, alpha.se=alpha.se, pch=pch, ...)
    )
  }
  
  plot.line <- trellis.par.get("plot.line")
  plot.symbol <- trellis.par.get("plot.symbol")
  xs <- if(is.factor(x)) {
    factor(c(levels(x) , rev(levels(x))), levels=levels(x))
  } else {
    xx <- sort(unique(x))
    c(xx, rev(xx))
  }
  means <- tapply(y, x, mean, na.rm = T)
  ses <- tapply(y, x, .se)
  
  panel.lines(head(xs, length(means)), means, col=col, type='o', pch=pch, cex=.8)
  panel.polygon(xs, c(means + ses, rev(means - ses)), col = col, alpha=alpha.se, border=NA)
}


# panel.mse_dotplot <- function(x, y, subscripts, horizontal=TRUE, col, ...) {
#
#   m = tapply(y, x, mean)
#   se = tapply(y, x, .se)
#
#   if(missing(col)) {
#     col = if('groups' %in% names(list(...))) {
#       trellis.par.get('superpose.symbol')$col
#     } else {
#       trellis.par.get('plot.symbol')$col
#     }
#   }
#
#   ux = as.numeric(unique(x))
#   rx <- mean(diff(sort(ux)))
#
#   lsegments(
#     x0 = ux-.2*rx,x1=ux+.2*rx,
#     y0 = m, y1 = m,
#     lwd=3, col=col
#   )
#
#   col = rep(col, length=length(m))
#
#   mapply(
#     function(.x, .y, .se, .col) {
#       # print(c(.x, .y, .se))
#       lpolygon(border = NA,
#         x = c(.x-.1*rx, .x+.1*rx, .x+.1*rx, .x-.1*rx),
#         y = c(.y-.se, .y-.se, .y+.se, .y+.se),
#         col=.col, alpha=.2)
#     }, ux, m, se, col)
#
#   panel.dotplot(jitter(as.numeric(x)),y,horizontal = horizontal, lwd = 0, col=col, subscripts=subscripts,...)
# }


table_as_counts_and_percentages <- function(tbl) {
  pct = sprintf('%2.1f', 100 * t(tbl) / colSums(tbl))
  
  t_tbl = t(tbl)
  
  m = matrix(mapply(function(p,c) {
    paste0(c, ' (', p, ')')
  }, c(pct), c(t_tbl)), nrow=nrow(t_tbl)
  )
  colnames(m) = colnames(t_tbl)
  rownames(m) = rownames(t_tbl)
  
  return(m)
}

logistic_summary <- function(glm_res, round=5) {
  stopifnot(
    family(glm_res)$family == 'binomial' &&
      family(glm_res)$link == 'logit'
  )
  
  summ = summary(glm_res)
  
  cf = summ$coefficients
  exp = matrix(round(digits = round, exp(cf[,1])))
  colnames(exp) = 'exp(Est)'
  
  cf = cbind(exp, cf)
  summ$coefficients = cf
  
  return (summ)
}


count_NA <- function(x) {
  sum(is.na(x))
}

mse_count <- function(x) {
  c(mean_se(x), 'N'=sum(!is.na(x)))
}


ebars.polygon = function (x, y, sem, alpha = 100/255, col = "black", fill = col,
                          stroke = col, border = NA, add_line = TRUE, lwd = 1, ...)
{
  
  if(missing(y)) {
    y = x
    x = seq_along(dim(y)[1])
  }
  
  if(missing(sem) && ncol(y) > 1) {
    sem = y[,2]
    y = y[,1]
  }
  
  is_finite = is.finite(y) & is.finite(sem)
  if (all(!is.finite(sem))) {
    is_finite <- is.finite(y)
    sem <- 0 * y
  }
  
  x = x[is_finite]
  y = y[is_finite]
  sem = sem[is_finite]
  sem = abs(sem)
  polygon(c(x, rev(x)), c(y + sem, rev(y - sem)), border = border,
          col = adjustcolor(fill, alpha))
  if (add_line)
    lines(x, y, col = stroke, lwd = lwd, ...)
}


#df <- df[order(levels(df$region)),]
############################################################
############################################################
#Alpha Diversity? Functions
# Tibble format?
#   columns, group,values
# values will be our x
############################################################
################################################################################
# Kruskal-Wallace Test
# qKW(df, df$clr_counts, df$FP)
# df%>%
#   group_by(ASV)%>%
#   summarize(KW=qKW(.,clr_counts,FP))
################################################################################
qKW=function(df,x,grouping,s='off'){
  if(s=='on'){print('Kruskal-Wallace vector');print(x)}
  #Test for negatives
  KW=kruskal.test(x ~ grouping, data = df)
  return(KW$p.value)
}
################################################################################
#return index from population vector 
#input a vector representing populations
################################################################################
# population vector
qShannon=function(x,s='off'){
  if(s=='on'){print('shannon vector');print(x)}
  x=x[x!=0];if(length(x)==0){return(NA)}
  s=sum(x);-sum(x/s*log(x/s))}

qEvenness=function(x,s='off'){
  if(s=='on'){print('evenness vector');print(x)}
  x=x[x!=0];if(length(x)==0){return(NA)};if(length(x)==1){return(1)}
  s=sum(x);-sum(x/s*log(x/s))/log(length(x))}

# y = reference population ratios. default is even distribution
# if distribution uneven need to make sure reference aligns
qIdealScore <- function(x, y = rep(1 / length(x), length(x)), s = 'off') {
  if (length(y) > length(x)) {
    x <- c(x, rep(0, length(y) - length(x)))
  }
  if (s == 'on') {
    print('Ideal Score vector')
    print(x)
  }
  sum(abs((x / sum(x)) - (y / sum(y)))) * 100
}

qBray <- function(x, y, s='off') {
  if (s == 'on') {
    print('Input vectors:')
    print(x)
    print(y)
  }
  sum(abs(x - y)) / sum(x + y)
}

qEU <- function(x, y, s='off') {
  if (s == 'on') {
    print('Input vectors:')
    print(x)
    print(y)
  }
  sum((x - y)^2)^0.5
}


################################################################################
inverse_simpson <- function(x){
  n <- sum(x)
  1/(sum(x * (x-1) / (n * (n-1)))) 
}

qRichness<- function(x){
  sum(x>0)
} # compare to vegan specnumber(x) 1 - sum((x/n)^2) 

shannon<-function(x){
  n <- sum(x)
  relative_abundance = ra=x[x>0]/n
  -sum(ra*log(ra))
} # compare to vegan diversity(x,index='shannon') 


simpson<- function(x){
  n <- sum(x)
  sum(x * (x-1) / (n * (n-1))) 
} # compare to vegan diversity(x,index='simpson') 1 - sum((x/n)^2
##################################################################
################################################################################
untried_perform_ttest <- function(df, group_var, count_var,s='off') {
  if(s=='on'){print('grouping variables');print(group_var);print('counting vector');print(count_var)}
  
  stats = c("sd", "mean")
  df %>%
    group_by({{group_var}},Type)  %>%
    summarize(
      ttest_p_value = tryCatch(t.test({{count_var}} ~ group_var)$p.value, error = function(e) NA),
      mean = mean(count_var, na.rm = TRUE),
      sd = sd(count_var, na.rm = TRUE),
      ttest_vector = toString(count_var),
      count_var = sum(count_var),
      .groups = 'drop'
    ) %>%
    mutate(across(all_of(stats), ~replace(., is.na(.), 0))) %>%
    mutate(adjusted_p_value = p.adjust(ttest_p_value, method = "fdr")) %>%
    mutate(significance = case_when(
      adjusted_p_value < 0.0001 ~ "****",
      adjusted_p_value < 0.001 ~ "***",
      adjusted_p_value < 0.01 ~ "**",
      adjusted_p_value < 0.05 ~ "*",
      adjusted_p_value >= 0.05 ~ "ns",
      TRUE ~ "unknown"
    )) %>%
    filter(!is.na(ttest_p_value))%>%
    select({{group_var}},ttest_p_value, adjusted_p_value, significance, mean, ttest_vector, everything()) %>%
    arrange(ttest_p_value) %>%
    mutate(
      across(all_of(stats), ~signif(., digits = 3)),
      adjusted_p_value = p.adjust(ttest_p_value, method = "fdr"),
      ttest_p_value = sprintf("%.3e", ttest_p_value),
      adjusted_p_value = sprintf("%.2e", adjusted_p_value)
    )
  return(df)
}
hash1=function(){
  hash_line=paste(c(rep('#',80)),collapse="");return(hash_line)}
hash2=function(){
  ################################################################################
}

hash=paste(c(rep('#',80)),collapse="")
################################################################################
log_runtime <- function(start_time, end_time, function_name, log_file = "runtime_log.txt") {
  runtime <- end_time - start_time
  log_entry <- paste(Sys.time(), "Function:", function_name, "Runtime:", runtime, "seconds", "\n")
  
  # Append the log entry to the specified log file
  write(log_entry, file = log_file, append = TRUE)
}
################################################################################
# write file to csv (names vector, filepath, prefix)
################################################################################
qWrite<- function(dataframe_names, output_data= NA, p_title=NA) {
  #qWrite('loadings_long_df',output_data,p_title)
  
  # Retrieve the data frames from the environment
  dataframes <- mget(dataframe_names, envir = .GlobalEnv)
  if(is.na(output_data)){output_data <- mget('output_data', envir = .GlobalEnv)}
  
  # Check if p_title exists, otherwise use script_title
  if(is.na(p_title)) {
    if(exists("p_title", envir = .GlobalEnv)) {
      p_title <- get("p_title", envir = .GlobalEnv)
    } else if(exists("script_title", envir = .GlobalEnv)) {
      p_title <- get("script_title", envir = .GlobalEnv)
    } else {
      stop("Neither p_title nor script_title found in the environment.")
    }
  }
  
  # Iterate through the list of dataframes and their names
  for (name in dataframe_names) {
    df <- dataframes[[name]]
    filename <- paste0(output_data, p_title, '_', name, '.csv')
    qPrint(filename)
    write.csv(df, filename, row.names = FALSE)
  }
}

################################################################################
# read file from csv (names vector, filepath, prefix)
#qRead(dataframe_names, output_data, p_title)
################################################################################
qRead <- function(dataframe_names, output_data= NA, p_title=NA) {
  
  #qRead(dataframe_names)
  if(is.na(output_data)){output_data <- mget('output_data', envir = .GlobalEnv)}
  
  # Check if p_title exists, otherwise use script_title
  if(is.na(p_title)) {
    if(exists("p_title", envir = .GlobalEnv)) {
      p_title <- get("p_title", envir = .GlobalEnv)
    } else if(exists("script_title", envir = .GlobalEnv)) {
      p_title <- get("script_title", envir = .GlobalEnv)
    } else {
      stop("Neither p_title nor script_title found in the environment.")
    }
  }
  
  dataframes <- list()
  
  # Iterate over the vector of names
  for (name in dataframe_names) {
    # Construct the filename based on the output directory and title
    filename <- paste0(output_data, p_title, '_', name, '.csv')
    
    # Read the CSV file into a data frame
    df <- read.csv(filename, stringsAsFactors = FALSE)
    
    # Add the data frame to the list with the name as the key
    dataframes[[name]] <- df
  }
  
  # Assign the data frames to the global environment
  list2env(dataframes, envir = .GlobalEnv)
}

################################################################################
qHead <- function(data, n_cols = 6, n_rows = 3, max_colname_length = 20) {
  # Check if input is a data frame or matrix
  if (!is.data.frame(data) && !is.matrix(data)) {
    stop("Input must be a data frame or matrix.")
  }
  
  # Truncate column names and ensure uniqueness
  colnames(data) <- str_trunc(colnames(data), width = max_colname_length, side = "right", ellipsis = "...")
  
  # Ensure unique column names by adding a prefix if needed
  colnames(data) <- make.unique(colnames(data), sep = "_")
  
  # Print a subset of the data (up to n_cols and n_rows)
  if (is.matrix(data)) {
    data <- as.data.frame(data)
  }
  
  # Print the data
  print(head(data %>% select(1:n_cols), n_rows))
}
################################################################################
# mean centering a data frame by category sub groups
################################################################################
mean_normalizing_by_category <- function(df, category_col) {
  # df with columns = features rows = observations row.names=identifier
  data_cols <- names(df)
  
  # Apply xPlode_sample_name to remove rownames and add meta data tied to them
  exploded_df <- df %>% xPlode_sample_name()
  
  # Identify the meta_data columns and data columns
  meta_data_cols <- setdiff(names(exploded_df), data_cols)
  
  mean_centered_df <- exploded_df %>%
    split(.[[category_col]]) %>%
    lapply(function(sub_df) {
      # Separate meta_data and data columns
      sub_meta_data <- sub_df[, meta_data_cols, drop = FALSE]
      sub_data <- sub_df[, data_cols, drop = FALSE]
      
      # Calculate the column-wise (feature) means
      sub_mean_standard <- colMeans(sub_data)
      
      sub_mean_centered_data <- sub_data %>%
        t() %>%
        `/`(sub_mean_standard) %>%
        t() %>%
        as.data.frame() %>%
        mutate(across(everything(), ~ replace_na(.x, 0))) # handle 0 count columns
      
      
      # Combine meta_data with normalized data columns
      sub_mean_centered_df <- cbind(sub_meta_data, sub_mean_centered_data)
      
      return(sub_mean_centered_df)
    }) %>%
    do.call(rbind, .) %>%
    {rownames(.) <- NULL; .} %>%  # Remove row names
    imPlode_sample_name() # Apply imPlode_sample_name to reverse xPlode
  
  return(mean_centered_df)
}
################################################################################
# Define a function to perform NMDS with increasing k
nmds_with_increasing_k <- function(data, max_tries = 100, max_iterations = 999) {
  
  #example: results <- nmds_with_increasing_k(data)
  
  # Compute distance matrix
  dist_matrix <- vegdist(data, method = "bray")
  
  # Initialize variables to store results
  stress_values <- c()
  k_values <- c()
  
  # Start with k = 1 and increase until convergence or max_tries reached
  k <- 1
  converged <- FALSE
  
  while (!converged && k <= max_tries) {
    # Perform PCA for initialization
    qPrint(k)
    set.seed(123)
    pca_result <- prcomp(dist_matrix, scale. = FALSE)
    init <- pca_result$x[, 1:k]
    
    # Perform NMDS with current k
    nmds_result <- metaMDS(dist_matrix, k = k, 
                           maxit = 999, 
                           trymax = 250,
                           autotransform = FALSE, init = init,wascores = TRUE)
    
    # Check convergence
    if (nmds_result$converged) {
      converged <- TRUE
      # Store stress value and k
      stress_values <- c(stress_values, nmds_result$stress)
      k_values <- c(k_values, k)
    } else {
      # Store non-converged stress (NA) and k
      stress_values <- c(stress_values, NA)
      k_values <- c(k_values, k)
    }
    
    # Increase k
    k <- k + 1
    qPrint(k)
  }
  
  # Return a data frame with k values and corresponding stress
  results_df <- data.frame(K = k_values, Stress = stress_values)
  qPrint(results_df)
  write.csv(results_df,'nmds_k_results.csv')
  return(nmds_result)
}
################################################################################
# xAgg aggregate an exploded matrix by sub dividing 
################################################################################

xAgg <- function(dfx, aggregate_columns) {
  # dfx=df1; aggregate_columns='primer_set'
  # Example usage: result_df <- xAgg(dfx, c('Lat_Location','Type','Species'))
  qPrint(aggregate_columns)
  # Check if all specified columns exist in the data frame
  missing_cols <- aggregate_columns[!aggregate_columns %in% colnames(dfx)]
  
  # If there are missing columns, return an error
  if (length(missing_cols) > 0) {
    stop(paste("The following columns are not found in the data frame:", paste(missing_cols, collapse = ", ")))
  }
  
  # Remove excess metadata columns that are not part of the aggregation
  dfx <- dfx %>% select(-any_of(setdiff(meta_names, aggregate_columns)))
  
  # Get unique combinations of the aggregation columns
  group_combinations <- dfx %>%
    select(any_of(aggregate_columns)) %>%
    distinct()
  
  # Initialize an empty data frame to hold the summarized results
  dfx_summarized <- data.frame(matrix(ncol = ncol(dfx) - length(aggregate_columns), 
                                      nrow = nrow(group_combinations)))
  colnames(dfx_summarized) <- names(dfx)[!names(dfx) %in% aggregate_columns]  # Set column names to ASV names
  
  # Loop through each unique group combination to calculate sums
  for (combination_row in 1:nrow(group_combinations)) {
    group_name <- paste(group_combinations[combination_row, ], collapse = '_')
    tPrint(group_name)
    
    if(ncol(group_combinations)==1){
      # Subset the data frame to include only the current group combination
      ag_group <- as.data.frame(group_combinations[combination_row, ]) %>%
        setNames(aggregate_columns)%>%
        left_join(dfx) %>%
        select(-all_of(aggregate_columns))
    }else{
      
      # Subset the data frame to include only the current group combination
      ag_group <- group_combinations[combination_row, ]%>%
        left_join(dfx) %>%
        select(-all_of(aggregate_columns))
    }  
    
    # Calculate column sums for the current group and store them in the summarized data frame
    dfx_summarized[combination_row, ] <- colSums(ag_group, na.rm = TRUE)
  }
  
  # Combine the group combinations with their corresponding summarized data
  dfx <- cbind(group_combinations, dfx_summarized)
  
  return(dfx)  # Return the resulting data frame
}
################################################################################
# xAgg_prevalence aggregate an exploded matrix by subdividing (only columns that meet prevalence) 
################################################################################

xAgg_prevalence <- function(dfx, aggregate_columns,threshold) {
  # dfx=df1; aggregate_columns='primer_set'
  # Example usage: result_df <- xAgg(dfx, c('Lat_Location','Type','Species'))
  qPrint(aggregate_columns)
  # Check if all specified columns exist in the data frame
  missing_cols <- aggregate_columns[!aggregate_columns %in% colnames(dfx)]
  
  # If there are missing columns, return an error
  if (length(missing_cols) > 0) {
    stop(paste("The following columns are not found in the data frame:", paste(missing_cols, collapse = ", ")))
  }
  
  # Remove excess metadata columns that are not part of the aggregation
  dfx <- dfx %>% select(-any_of(setdiff(meta_names, aggregate_columns)))
  
  # Get unique combinations of the aggregation columns
  group_combinations <- dfx %>%
    select(any_of(aggregate_columns)) %>%
    distinct()
  
  # Initialize an empty data frame to hold the summarized results
  dfx_summarized <- data.frame(matrix(ncol = ncol(dfx) - length(aggregate_columns), 
                                      nrow = nrow(group_combinations)))
  colnames(dfx_summarized) <- names(dfx)[!names(dfx) %in% aggregate_columns]  # Set column names to ASV names
  
  # Loop through each unique group combination to calculate sums
  for (combination_row in 1:nrow(group_combinations)) {
    group_name <- paste(group_combinations[combination_row, ], collapse = '_')
    tPrint(group_name)
    
    if(ncol(group_combinations)==1){
      # Subset the data frame to include only the current group combination
      ag_group <- as.data.frame(group_combinations[combination_row, ]) %>%
        setNames(aggregate_columns)%>%
        left_join(dfx) %>%
        select(-all_of(aggregate_columns))
      
      prevalence <- colSums(ag_group > 0) / nrow(ag_group)
      ag_group[, prevalence < threshold] <- 0
    }else{
      
      # Subset the data frame to include only the current group combination
      ag_group <- group_combinations[combination_row, ]%>%
        left_join(dfx) %>%
        select(-all_of(aggregate_columns))
      
      prevalence <- colSums(ag_group > 0) / nrow(ag_group)
      ag_group[, prevalence < threshold] <- 0
    }  
    
    # Calculate column sums for the current group and store them in the summarized data frame
    dfx_summarized[combination_row, ] <- colSums(ag_group, na.rm = TRUE)
  }
  
  # Combine the group combinations with their corresponding summarized data
  dfx <- cbind(group_combinations, dfx_summarized)
  
  return(dfx)  # Return the resulting data frame
}
###############################################################################
# xAgg_mean aggregate an exploded matrix by subsampling by mean
################################################################################

xAgg_mean <- function(dfx, aggregate_columns) {
  
  # Example usage: result_df <- xAgg(dfx, c('Lat_Location','Type','Species'))
  
  # Check if all specified columns exist in the data frame
  missing_cols <- aggregate_columns[!aggregate_columns %in% colnames(dfx)]
  
  # If there are missing columns, return an error
  if (length(missing_cols) > 0) {
    stop(paste("The following columns are not found in the data frame:", paste(missing_cols, collapse = ", ")))
  }
  
  # Remove excess metadata columns that are not part of the aggregation
  dfx1 <- dfx %>% select(-any_of(setdiff(meta_names, aggregate_columns)))
  
  # Get unique combinations of the aggregation columns
  group_combinations <- dfx1 %>%
    select(aggregate_columns) %>%
    distinct()
  
  # Initialize an empty data frame to hold the summarized results
  dfx_summarized <- data.frame(matrix(ncol = ncol(dfx1) - length(aggregate_columns), 
                                      nrow = nrow(group_combinations)))
  colnames(dfx_summarized) <- names(dfx1)[!names(dfx1) %in% aggregate_columns]  # Set column names to ASV names
  
  # Loop through each unique group combination to calculate sums
  for (combination_row in 1:nrow(group_combinations)) {
    group_name <- paste(group_combinations[combination_row, ], collapse = '_')
    tPrint(group_name)
    
    if(ncol(group_combinations)==1){
      # Subset the data frame to include only the current group combination
      ag_group <- as.data.frame(group_combinations[combination_row, ]) %>%
        setNames(aggregate_columns)%>%
        left_join(dfx1) %>%
        select(-all_of(aggregate_columns))
    }else{
      
      # Subset the data frame to include only the current group combination
      ag_group <- group_combinations[combination_row, ]%>%
        left_join(dfx1) %>%
        select(-all_of(aggregate_columns))
    }  
    
    # Calculate column sums for the current group and store them in the summarized data frame
    dfx_summarized[combination_row, ] <- colMeans(ag_group, na.rm = TRUE)
  }
  
  # Combine the group combinations with their corresponding summarized data
  dfx2 <- cbind(group_combinations, dfx_summarized)
  
  return(dfx2)  # Return the resulting data frame
}
##############################################################################
# generate simplified taxon labels
#df = df_matrix;group = 'sample_type'
##############################################################################
feature_labels <- function(group = 'feature', df = df_matrix,averaging_group='sample_name') {
  # Ensure 'feature' is included in the group list
  feature_names <- names(df)
  if (!('feature' %in% group)) {
    group <- c(group, 'feature')
  }
  
  # Function to generate the new feature label based on taxonomy
  generate_new_feature_label <- function(feature) {
    # Example: generate_new_feature_label("k__Bacteria;p__Firmicutes;c__Bacilli;o__Lactobacillales;f__;g__Lactobacillus;s__uncultured")
    
    # Split the feature taxonomic chain
    feature_split <- strsplit(feature, ";")[[1]]
    num_segments <- length(feature_split)
    
    # Start from the tail and walk backward to find the first valid piece
    idx <- num_segments
    while (
      idx > 1 &&
      (grepl("__$", feature_split[idx]) ||
       grepl("uncultured", feature_split[idx], ignore.case = TRUE) ||
       grepl("unclassified", feature_split[idx], ignore.case = TRUE))
    ) {
      idx <- idx - 1
    }
    
    # Always include the valid segment
    start_idx <- idx
    
    # If the next one is uncultured/unclassified, include one step deeper too
    if (idx < num_segments) {
      next_seg <- feature_split[idx + 1]
      if (grepl("uncultured", next_seg, ignore.case = TRUE) ||
          grepl("unclassified", next_seg, ignore.case = TRUE)) {
        start_idx <- idx
        num_segments <- idx + 1
      } else {
        num_segments <- idx
      }
    } else {
      num_segments <- idx
    }
    
    # Return the formatted label from the selected segment onward
    return(paste(feature_split[start_idx:num_segments], collapse = ";"))
  }
  
  
  # Process the input data frame
  df_processed <- df %>%
    as.data.frame() %>%
    xPlode_sample_name() %>% 
    pivot_longer(cols = all_of(feature_names), names_to = 'feature', values_to = 'counts')
  
  if (taxa_levs == 'ASV') {
    df_processed <- df_processed %>%
      mutate(ASV=feature)%>%
      left_join(ASV_taxa %>% select(ASV, taxa), by = "ASV")
  } else {
    df_processed <- df_processed %>%
      mutate(taxa = feature)
  }
  
  df_processed1<-df_processed%>%
    mutate(
      Domain = sapply(taxa, extract_domain),  # Assuming extract_domain() is defined elsewhere
      feature_label_original = sapply(taxa, generate_new_feature_label),
      feature_label = if_else(feature_label_original == '__', 'unclassified', feature_label_original),
      feature_label = sub("^p__", "", feature_label)  # Clean up 'p__' prefix if needed
    ) %>%
    group_by(feature)%>%
    mutate(feature_counts=sum(counts))%>%
    ungroup() %>%
    mutate(total_counts=sum(counts))%>%
    mutate(total_rel_abun=feature_counts/total_counts)%>%
    
    # group_by(across(all_of(group)),feature)%>%
    # mutate(group_feature_counts=sum(counts))%>%
    # group_by(across(all_of(group)))%>%
    # mutate(group_counts=sum(counts))%>%
    # ungroup() %>%
    # mutate(group_rel_abun2=group_feature_counts/group_counts)%>%
    
    group_by(sample_name) %>%
    mutate(sample_counts = sum(counts)) %>%
    ungroup() %>%
    mutate(rel_abun=counts/sample_counts)%>%
#### added
        group_by(across(all_of(c(group,averaging_group))), feature_label,feature_label_original, Domain,taxa,total_rel_abun) %>%
    summarize(average_rel_abun = mean(rel_abun), .groups = "drop") %>%
    ####
    #group_by(feature, feature_label, Domain) %>%
    #mutate(group_rel_abun = rel_abun) %>%
    group_by(across(all_of(group)), feature_label,feature_label_original, Domain,taxa,total_rel_abun) %>%
    summarize(group_mean_rel_abun = mean(average_rel_abun), .groups = "drop") %>%
    ungroup() %>%
    mutate(
      rel_abun_label = paste0(signif(100 * group_mean_rel_abun, 2), '%'),
      total_rel_abun_label = paste0(signif(100 * total_rel_abun, 2), '%'),
      feature_label2 = paste0("<span style='color:", palette_color[Domain], "'><i>", feature_label, "</i> ", rel_abun_label, "</span>"),
      feature_label3 = paste0(feature_label, ' ', signif(100 * group_mean_rel_abun, 2), '%'),
      total_feature_label = paste0("<span style='color:", palette_color[Domain], "'><i>", feature_label, "</i> ", total_rel_abun_label, "</span>"),
    ) %>%
    arrange(desc(group_mean_rel_abun)) %>%
    mutate(plot_order_test = factor(feature_label3, levels = rev(unique(feature_label3))))%>%
    mutate(plot_order = factor(feature_label2, levels = rev(unique(feature_label2))))
  
  return(df_processed1)
}
##############################################################################
# Kruskal Wallis or Mann_Whitney_Test NEW
#df = df_matrix; testing_group = y_axis_group; category_group = test_across
##############################################################################
Kruskal_Mann_Whitney_Test <- function(df = df_matrix, testing_group = "y_axis_group", category_group = "test_across", collapse_data_used = FALSE) {
  # Example usage: kw_group_results = Kruskal_Mann_Whitney_Test(df_matrix, plotting_set)
  
  dfx <- df %>%
    xPlode_sample_name() %>%
    ungroup()
  
  kw_group_results <- data.frame()
  
  unique_categories <- dfx %>%
    distinct(across(all_of(category_group))) %>%
    split(seq(nrow(.)))
  
  for (category in unique_categories) {
    category_df <- as.data.frame(category)
    category_str <- paste(category_df, collapse = "_")
    
    category_data1 <- dfx %>%
      filter(across(all_of(category_group), ~ . %in% category))
    
    # Prepare category columns for skipped rows
    category_columns <- as.list(category_df)
    names(category_columns) <- category_group
    
    if (nrow(category_data1) < 2) {
      warning(paste("Skipping category", category_str, "due to insufficient rows"))
      kw_group_results <- bind_rows(kw_group_results,
                                    tibble(
                                      feature = NA,
                                      estimate = NA,
                                      statistic = NA,
                                      p.value = 1,
                                      testing = testing_group,
                                      test_type = NA,
                                      adjusted_pvalue = 1,
                                      significance = "99",
                                      adjusted_significance = "99",
                                      adj_check = NA,
                                      !!!category_columns  # unquote-splice category columns
                                    )
      )
      next
    }
    
    category_data <- category_data1 %>%
      imPlode_sample_name() %>%
      select(where(~ sum(.) != 0)) %>%
      # {
      #   pseudo_count <- min(.[. > 0], na.rm = TRUE) / 2
      #   . + pseudo_count
      # } %>%
      t() %>% as.data.frame() %>%
      mutate(across(everything(), ~ . / sum(.))) %>%
      t() %>%
      #clr() %>%
      as.data.frame() %>%
      xPlode_sample_name()
    
    check <- category_data %>%
      select(all_of(testing_group)) %>%
      distinct() %>%
      pull()
    
    cat("Number of unique categories in", testing_group, "for", category_str, ":", length(check), "\n")
    
    if (length(check) < 2) {
      warning(paste("Skipping category", category_str, "due to insufficient unique categories"))
      kw_group_results <- bind_rows(kw_group_results,
                                    tibble(
                                      feature = NA,
                                      estimate = NA,
                                      statistic = NA,
                                      p.value = 1,
                                      testing = testing_group,
                                      test_type = NA,
                                      adjusted_pvalue = 1,
                                      significance = "ns",
                                      adjusted_significance = "ns",
                                      adj_check = NA,
                                      !!!category_columns
                                    )
      )
      next
    }
    
    test_type <- if (length(check) == 2) {
      "Welch’s t-test"
    } else {
      "Kruskal-Wallis"
    }
    test_func <- if (length(check) == 2) wilcox.test else kruskal.test
    
    for (group in testing_group) {
      group_var <- category_data[[group]]
      
      if (length(unique(group_var)) > 1) {
        # new
        feature_data <- category_data %>% select(-any_of(meta_names))
        
        # changing
        # test_results <- category_data %>%
        #   select(-any_of(meta_names)) %>%
        test_results <- feature_data %>%
          map_df(function(.x) {
            tryCatch(
              broom::tidy(test_func(.x ~ group_var)),
              error = function(e) {
                tibble(
                  estimate = NA,
                  statistic = NA,
                  p.value = 1
                )
              }
            )
          }, .id = "feature") %>%
          
          mutate(data_used = if (collapse_data_used) {
            map_chr(.$feature, function(f) {
              vals <- feature_data[[f]]
              grouped_vals <- split(vals, group_var)
              paste(
                names(grouped_vals),
                map(grouped_vals, ~ paste0(signif(.x, 4), collapse = ", ")),
                sep = ": ",
                collapse = " | "
              )
            })
          } else {
            NA_character_
          }) %>%
          mutate(
            testing = group,
            test_type = test_type,
            adjusted_pvalue = p.adjust(p.value, method = "BH"),
            significance = case_when(
              p.value < 0.001 ~ "***",
              p.value < 0.01 ~ "**",
              p.value < 0.05 ~ "*",
              TRUE ~ "ns"
            ),
            adjusted_significance = case_when(
              adjusted_pvalue < 0.001 ~ "***",
              adjusted_pvalue < 0.01 ~ "**",
              adjusted_pvalue < 0.05 ~ "*",
              TRUE ~ "ns"
            ),
            adj_check = adjusted_pvalue / p.value
          ) %>%
          bind_cols(tibble(!!!category_columns))
        
        
        kw_group_results <- bind_rows(kw_group_results, test_results)
      } else {
        warning(paste("Skipping group", group, "in category", category_str, "due to only one unique category."))
        kw_group_results <- bind_rows(kw_group_results,
                                      tibble(
                                        feature = NA,
                                        estimate = NA,
                                        statistic = NA,
                                        p.value = 1,
                                        testing = group,
                                        test_type = NA,
                                        adjusted_pvalue = 1,
                                        significance = "ns",
                                        adjusted_significance = "ns",
                                        adj_check = NA,
                                        !!!category_columns
                                      )
        )
      }
    }
  }
  
  return(kw_group_results)
}
################################################################################
################################################################################
################################################################################
################################################################################
################################################################################
# end? ANCOMBC
#global_formula <- paste(c(testing_group, category_group), collapse = " + ")
################################################################################
ANCOM_BC_Test <- function(df, testing_group, category_group=NA, adjust_method = "BH",testing_formula=NA,contrast=NULL,tax_level = NULL) {
  # Example:
  # ANCOM_group_results <- ANCOM_BC_Test(df = df_matrix, testing_group = y_axis_group, category_group = test_across)
  
  #testing
  # category_group=NA; adjust_method = "BH";testing_formula=NA;contrast=NULL
  # df = df_matrix; testing_group = y_axis_group; category_group = test_across
  # tax_level='Genus'
  
  #table(sample_data(physeq_obj)$extraction_method)

  
  library(dplyr)
  library(tidyr)
  library(phyloseq)
  library(ANCOMBC)
  
  # if (inherits(testing_formula, "formula")) {
  #   testing_formula1 <- testing_formula
  # } else if (is.character(testing_formula)) {
  #   if (!is.na(testing_formula)) {
  #     testing_formula1 <- as.formula(paste("~",testing_formula))
  #   } else {
  #     testing_formula1 <- as.formula(paste("~", testing_group))
  #   }
  # } else {
  #   testing_formula1 <- as.formula(paste("~", testing_group))
  # }
  
  
  if (!is.na(testing_formula)) {
    testing_formula1 <- testing_formula
  } else {
    testing_formula1 <- testing_group
  }

  dfx <- df %>%
    xPlode_sample_name() %>%
    select(-setdiff(meta_names,c('sample_name',category_group,testing_group))) %>% 
    ungroup()
  
  
  if (length(category_group) == 1 && is.na(category_group)) {
    dfx$default_grouping_category='none'
    category_group='default_grouping_category'
  }
  
  ANCOM_group_results <- data.frame()
  
  # Extract unique categories for grouping
  unique_categories <- dfx %>%
    distinct(across(all_of(category_group))) %>%
    split(seq(nrow(.)))
  
  # Iterate over each category
  for (category in unique_categories) {
    qPrint(category)
    category_str <- paste(category, collapse = "_")
    
    # Create a list of category values
    category_vals <- as.list(category)
    
    # Filter data for the current category
    category_data1 <- dfx %>%
      filter(if_any(all_of(category_group), ~ . %in% category)) %>%
      select(-any_of(c("default_grouping_category"))) %>% 
      imPlode_sample_name() %>%
      select(where(~ sum(.) != 0)) %>%
      xPlode_sample_name()
    
    OTU <- category_data1 %>% imPlode_sample_name()
    
    # Prepare taxa data
    TAX1 <- OTU %>%
      t() %>%
      as.data.frame() %>%
      mutate(Taxa = rownames(.)) %>%
      select(Taxa)
    
    # Handle ASV-specific processing
    if (taxa_levs == 'ASV') {
      if (!exists("ASV_taxa")) {
        ASV_taxa <- read.csv('data_tables/raw_ASV_taxa.csv')  # Or update with the actual path
      }
      TAX1 <- TAX1 %>%
        rename(ASV = Taxa) %>%
        left_join(ASV_taxa, by = "ASV")
    }
    
    # Taxonomy column splitting
    TAX <- TAX1 %>%
      mutate(Taxa = str_replace_all(Taxa, " ", "")) %>%  # Remove all spaces
      separate(Taxa, into = c("Domain", "Phylum", "Class", "Order", "Family", "Genus", "Species"),
               sep = ";", fill = "right") %>%
      mutate(across(everything(), ~ sub("^.*__", "", .)))
    
    # Extract and prepare metadata
    META <- category_data1 %>%
      select(any_of(meta_names)) %>%
      mutate(row_name=sample_name) %>%
      column_to_rownames(var='row_name')
    
    # Create phyloseq object
    physeq_obj <- phyloseq(
      otu_table(as.matrix(OTU), taxa_are_rows = FALSE),
      tax_table(as.matrix(TAX)),
      sample_data(META)
    )
    # strsplit(testing_formula1, split = "\\s*\\+\\s*")
    # strsplit(testing_formula, split = "\\s*\\+\\s*")
    # Run ANCOMBC2 on the phyloseq object
    ancom_out <- ancombc2(
      data = physeq_obj,
      tax_level = tax_level,
      fix_formula = testing_formula1, # can use formula
      p_adj_method = adjust_method,
      prv_cut = 0.10, # minimum prevalence
      lib_cut = 1000, # minimum sample count
      s0_perc = 0.05, # sensitivity adjustment?
      group = testing_group,
      alpha = 0.05, # significance limit 
      n_cl = 1, # nodes to be forked?
      verbose = TRUE,
      global = FALSE, 
      #lfc_control = list(contrast = contrast),
      iter_control = list(tol = 1e-2, max_iter = 50, verbose = TRUE),
      em_control = list(tol = 1e-05, max_iter = 100),
      lme_control = lme4::lmerControl(),
      mdfdr_control = list(fwer_ctrl_method = "holm", B = 100),
      trend_control = list(contrast = NULL, node = NULL, solver = "ECOS", B = 100)
    )
    names(META)
    # Extract the results
    # Determine available prefixes in the column names
    available_parts <- unique(gsub("_.+", "", colnames(ancom_out$res)[-1]))  # remove 'taxon'
    
    # Build the pivot pattern dynamically
    pattern <- paste0("(", paste(available_parts, collapse = "|"), ")_(.*)")
    
    # Pivot the result
    res_df <- ancom_out$res %>%
      as.data.frame() %>%
      pivot_longer(
        cols = -taxon,
        names_to = c(".value", "location"),
        names_pattern = pattern
      ) %>%
      {
        # If 'q' is present, rename to adjust_method
        if ("q" %in% available_parts) {
          rename(., !!paste0(adjust_method, "_value") := q)
        } else {
          .
        }
      } %>%
      mutate(
        significance = if ("p" %in% available_parts) ifelse(p < 0.05, "yes", "no") else NA,
        adjusted_significance = if ("q" %in% available_parts) ifelse(!!sym(paste0(adjust_method, "_value")) < 0.05, "yes", "no") else NA,
        test_type = "ANCOM-BC",
        testing = testing_group,
        !!paste(category_group, collapse = "_") := category_str,
        !!!category_vals
      ) %>%
      select(
        taxon,
        any_of(c(paste0(adjust_method, "_value"), "adjusted_significance", "lfc", "location",
                 "p", "significance", "se", "W", "diff", "passed_ss")),
        test_type,
        testing,
        all_of(category_group),
        !!paste(category_group, collapse = "_")
      )
    
    # Combine the results from each category
    ANCOM_group_results <- bind_rows(ANCOM_group_results, res_df)
  }
  ANCOM_group_results=ANCOM_group_results %>% 
    mutate(feature=taxon,
           p.value=p,
           adjusted_pvalue=BH_value) %>% 
    mutate(significance = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01 ~ "**",
      p.value < 0.05 ~ "*",
      TRUE ~ "ns"
    )) %>%
    mutate(adjusted_significance = case_when(
      adjusted_pvalue < 0.001 ~ "***",
      adjusted_pvalue < 0.01 ~ "**",
      adjusted_pvalue < 0.05 ~ "*",
      TRUE ~ "ns"
    )) %>%
    mutate(adj_check = adjusted_pvalue / p.value) %>%
    ungroup()
  
  return(ANCOM_group_results)
}



################################################################################
# end?
################################################################################
sc_log_labels <- function(x) {
  sapply(x, function(val) {
    if (is.na(val)) {
      return(NA)  # Return NA if the value is missing
    } else if (val == 1*sc) {
      return(expression(10^0))
    } else {val=val/sc
    return(as.expression(bquote(10^.(round(log10(val))))))
    }
  })
}
################################################################################
################################################################################
# end?
################################################################################
library(scales)

scale_x_log10_shift <- function(shift = 0, ...) {
  # Create a shifted log10 transformation
  scale_x_continuous(
    trans = trans_new(
      "log10_shifted",
      transform = function(x) log10(x) + shift,   # add shift to move right
      inverse   = function(x) 10^(x - shift)      # subtract shift to map back
    ),
    ...
  )
}



################################################################################
################################################################################
# end?
################################################################################
log10_labels_percent <- function(x) {
  # Converts:
  # 1, 10, 100 → "1", "10", "100"
  # 0.01, 0.1, 1 → ".01", ".1", "1"
  
  out <- vapply(x, function(val) {
    if (is.na(val)) return(NA_character_)
    
    if (val < 1) {
      s <- format(val, digits = 6, nsmall = 3, scientific = FALSE, trim = TRUE)
      s <- sub("^0", "", s)
      s <- sub("0+$", "", s)
      s <- sub("\\.$", "", s)
    } else {
      s <- formatC(val, format = "f", digits = 0)
    }
    s
  }, character(1))
  
  out
}


################################################################################
# end?
################################################################################
library(scales)

# transformation with adjustable factor
log10_decimal <- function(factor = 1) {
  offset <- log10(factor)
  trans_new(
    name      = paste0("log10_factor_", factor),
    transform = function(y) log10(y) + offset,
    inverse   = function(y) 10^(y - offset),
    breaks    = log_breaks(base = 10),
    format    = label_number(accuracy = 1)   # 1 sig digit
  )
}

#   scale_x_continuous(trans = log10_decimal(factor = 100)) +

################################################################################
# end?
################################################################################
sc_labels <- function(x) {
  sapply(x, function(val) {
    if (is.na(val)) {
      return(NA)  # Return NA if the value is missing
    } else {val=val/sc
    return(val)
    }
  })
}
################################################################################
# end?
################################################################################
log_labels2 <- function(x) {
  sapply(x, function(val) {
    if (is.na(val)) {
      return(NA)  # Return NA if the value is missing
    } else if (val == 1) {
      return(expression(2^0))
    } else {val=val
    return(as.expression(bquote(2^.(round(log2(val))))))
    }
  })
}
################################################################################
# end?
################################################################################
custom_strip_text <- function(strip_colors) {
  theme(
    strip.text = element_text(color = function(label) strip_colors[label])
  )
}
################################################################################
# end?
################################################################################
adjust_labels <- function(x) {
  scales::trans_format("log", math_format(exp(.x)))(x)
}
custom_breaks <- function(x) {
  max_number=max(as.numeric(x))
  breaks=unique(x)
  return(breaks)
}
################################################################################
# end?
################################################################################
custom_labels <- function(x) {
  labels=c((rep('',(length(x)-1))),paste(length(x),taxa_plural))
  
  return(labels)
}
################################################################################
# end?
################################################################################
custom_breaks_labels <- function(x) {
  unique_x <- unique(x)  # Ensure breaks are unique values
  breaks <- tail(unique_x, 1)  # Get the last unique value if needed
  
  qPrint(breaks)
  qPrint(labels)
  
  labels <- length(unique_x)
  assign("labels_from_breaks", labels, envir = .GlobalEnv)
  qPrint(breaks)
  qPrint(labels)
  qPrint(labels_from_breaks)
  return(breaks)
}
################################################################################

################################################################################
extract_domain <- function(taxa) {
  if (grepl("archaea", taxa, ignore.case = TRUE)) {
    return("Archaea")
  } else if (grepl("bacteria", taxa, ignore.case = TRUE)) {
    return("Bacteria")
  } else if (grepl("eukaryot", taxa, ignore.case = TRUE)) {
    return("Eukaryote")
  } else {
    return("unknown")
  }
}
################################################################################

################################################################################
# Taxonomy extraction function (same as before)
extract_taxa <- function(taxa, target) {
  #extract_taxa(taxa='Muri,target='f__Muribaculaceae')
  if (grepl(target, taxa, ignore.case = TRUE)) {
    return(target)
  } else {
    return("no")
  }
}

# Generalized function to extract and calculate percentage for any given taxonomic level
extract_taxa_percentage <- function(long_dfx, name, target) {
  #extract_taxa_percentage(df=df,taxa='Muri',target='f__Muribaculaceae')
  # long_dfx=df_matrix%>%
  #   dfx=df_matrix%>%
  #     xPlode_sample_name()%>%
  #     pivot_longer(col=all_of(feature_names),names_to='feature',values_to='counts')%>%
  #     group_by(feature,across(any_of(test_across)))%>%
  #     mutate(feature_grouped_counts=sum(counts))%>%
  #     filter(feature_grouped_counts>0)%>%
  #     mutate(taxa=feature)%>%
  #     group_by(sample_name) %>%
  #     mutate(sample_counts=sum(counts))%>%
  #     ungroup()
  #   
  #   if(matrix_names[r,"taxa_levs"]=='ASV'){
  #     
  #     long_dfx=long_dfx%>%
  #       rename(ASV=taxa)%>%
  #       left_join(ASV_taxa%>%select(ASV,taxa,Family))%>%
  #       ungroup()
  #   }
  long_dfx%>%
    mutate(found = sapply(taxa, extract_taxa, target = target)) %>%
    # select(sample_name,feature,counts,found,sample_counts)%>%
    # distinct()%>%
    group_by(sample_name)%>%
    summarise(
      taxa_counts = sum(counts[found == target]),
      sample_counts=sum(counts),
      # sample_counts = mean(sample_counts),
      .groups = 'drop'
    ) %>%
    mutate(taxa_percentage = 100 * taxa_counts / sample_counts) %>%
    ungroup() %>%
    rename(!!paste0("smp_percent_", name) := taxa_percentage) %>%
    select(sample_name, !!paste0("smp_percent_", name))
}

################################################################################

################################################################################
fold_change_log2 <- function(x, y) {
  mean_x <- mean(x) + 1
  mean_y <- mean(y) + 1
  fold_change <- mean_x / mean_y
  fold_change_log2 <- log2(fold_change)
  return(fold_change_log2)
}
################################################################################
# checks for files existence before trying to read
################################################################################
qLoad <- function(file_path) {
  # Check if the file exists
  if (!file.exists(file_path)) {
    message(paste('\t',file_path, "does not exist."))
  }else{
    
    # Extract the filename without extension
    file_name <- tools::file_path_sans_ext(basename(file_path))
    
    # Determine file type and read accordingly
    if (grepl("\\.csv$", file_path, ignore.case = TRUE)) {
      data <- read.csv(file_path)
    } else if (grepl("\\.xlsx$", file_path, ignore.case = TRUE)) {
      data <- read_excel(file_path)
    } else {
      stop("\tUnsupported file type. Please provide a CSV or XLSX file.")
    }
    # Assign the data frame to a variable with the filename
    assign(file_name, data, envir = .GlobalEnv)
    
    message("\tFile successfully loaded:\t", basename(file_path))
  }
}
################################################################################
# creates directory from filepath... checks existence first
################################################################################
create_directory <- function(dir_path) {
  # Check if the directory exists
  if (!dir.exists(dir_path)) {
    dir.create(dir_path, recursive = TRUE)
    message("Directory created: ", dir_path)
  } else {
    message("Directory already exists: ", dir_path)
  }
}
################################################################################

################################################################################
vPrint <- function(x) {
  cat("c(", paste0("'", x, "'", collapse = ","), ")")
}

################################################################################
nvPrint <- function(x) {
  #stopifnot(is.vector(x) && !is.null(names(x)))  
  cat(paste0("'", names(x), "'='", x, "'", collapse = ",\n"), "\n")
}
################################################################################
qnvPrint <- function(x) {
  names(x)=x
  #stopifnot(is.vector(x) && !is.null(names(x)))  
  cat(paste0("'", names(x), "'='", x, "'", collapse = ",\n"), "\n")
}
################################################################################
# Function to get the reverse complement of a DNA sequence
reverse_complement <- function(seq) {
  as.character(reverseComplement(DNAString(seq)))
}
################################################################################
log_breaks <- 10^seq(0, 12, by = 2)
log_breaks <- c(0,10^seq(0, 12, by = 1))
log10_breaks <-seq(0, 12, by = 1)

log2_breaks <-seq(0, 12, by = 1)
fold_change_breaks <-seq(-12, 12, by = 1)


log10_labels_bold <- function(x) {
  sapply(x, function(val) {
    if (is.na(val)) {
      return(NA)  # Return NA if the value is missing
    } else {
      return(paste0("<b>10<sup>", val, "</sup></b>"))
    }
  })
}
fold_change_labels_bold <- function(x) {
  sapply(x, function(val) {
    if (is.na(val)) {
      return(NA)  # Return NA if the value is missing
    } else {
      return(paste0("<b>2<sup>", (val), "</sup></b>"))
    }
  })
}
sc_log10_labels_bold <- function(x) {
  sapply(x, function(val) {
    if (is.na(val)) {
      return(NA)  # Return NA if the value is missing
    } else {
      return(paste0("<b>10<sup>", (val-sc), "</sup></b>"))
    }
  })
}

sc_log10_labels <- function(x) {
  sapply(x, function(val) {
    if (is.na(val)) {
      return(NA)  # Return NA if the value is missing
    } else {
      val=val-sc
      return(as.expression(bquote(10^.(round(val)))))
    }
  })
}



log_labels <- function(x) {
  sapply(x, function(val) {
    if (is.na(val)) {
      return(NA)  # Return NA if the value is missing
    } else if (val == 1) {
      return(expression(10^0))
    } else {
      return(as.expression(bquote(10^.(round(log10(val))))))
    }
  })
}

log_labels_bold <- function(x) {
  # Requires theme(axis.text.y = element_markdown())
  sapply(x, function(val) {
    if (is.na(val)) {
      return(NA)  # Return NA if the value is missing
    } else {
      exponent <- round(log10(val))
      return(paste0("<b>10<sup>", exponent, "</sup></b>"))  # Apply bold to 10 and superscript to exponent
    }
  })
}
log2_labels_bold <- function(x) {
  # Requires theme(axis.text.y = element_markdown())
  sapply(x, function(val) {
    if (is.na(val)) {
      return(NA)  # Return NA if the value is missing
    } else {
      exponent <- round(log2(val))
      return(paste0("<b>2<sup>", exponent, "</sup></b>"))  # Apply bold to 10 and superscript to exponent
    }
  })
}
################################################################################



################################################################################
################################################################################
# function to run summarize data, run significance tests, and supply bracket and plotting info
################################################################################
summary_brackets <- function(
    df=df_plot1,
    axis_column = 'axis_name',
    dodge_column = NULL,
    value_column = "value",
    facet_columns = 'facet_name',
    testing_col='axis_name',
    test_type = NULL,
    adjust_method = "BH",# does this apply?
    dodge_width = 0.8,
    width = 0.8,
    log = FALSE,
    space_adj = 1,
    bracket_space_adj=1,
    tip_adj = 1,
    run_tests = TRUE,
    clear_ns_ANOVA=FALSE,
    clear_ns_message=FALSE,
    sample_id='sample_id',
    adj_y_max_columns=NULL,
    return = c("summary", "segments", "tests")
) {
  
  
  # test Default
  
  #dodge_column = NULL;
  # test Stefan
  

    # df = df_plot1;axis_column = "axis_name";value_column = "ideal_score";facet_columns = 'facet_name';
    # adj_y_max_columns=NULL;testing_col= "axis_name";test_type = NULL;adjust_method = "BH";
    # dodge_width = 0.8;width = 0.8;log = FALSE;space_adj = 1;bracket_space_adj=1;tip_adj = 1;
    # run_tests = TRUE;clear_ns_ANOVA=TRUE;clear_ns_message=FALSE;sample_id='sample_id';

  
  # test Figure 5
  
  # df=df_plot;axis_column = 'sampling_device';  dodge_column = NULL;  value_column = "value";
  # facet_columns = 'method';  testing_col='sampling_device';  test_type = NULL;
  # adjust_method = "BH";  dodge_width = 0.8;  width = 0.8;  log = FALSE;  space_adj = 1;
  # bracket_space_adj=1;  tip_adj = 1;  run_tests = TRUE;  clear_ns_ANOVA=FALSE;  clear_ns_message=FALSE;
  # sample_id='sample_name';  adj_y_max_columns=NULL;

  
  #test pacBio alpha
  
    # df = data_df;axis_column = x_axis_group;dodge_column = NULL;value_column = "value";
    # facet_columns = c(test_across,'metric');testing_col= x_axis_group;test_type = NULL;
    # adjust_method = "BH";dodge_width = 0.8;width = 0.8;log = FALSE;space_adj = 2;
    # bracket_space_adj=2.5;tip_adj = 2;run_tests = TRUE;sample_id='sample_name';
    # dodge_column = NULL;adj_y_max_columns='metric';clear_ns_ANOVA=FALSE;clear_ns_message=FALSE;
  
  

  #   
  # results <- summary_brackets(
  #   df = df_plot3,
  #   axis_column = "sample_type",
  #   dodge_column = "extraction_method",
  #   value_column = "value",
  #   facet_columns = NA,
  #   testing_col= "extraction_method",
  #   test_type = NULL,
  #   adjust_method = "BH",
  #   dodge_width = 0.8,
  #   width = 0.8,
  #   log = TRUE,
  #   space_adj = 1,
  # bracket_space_adj=1,
  #   tip_adj = 1,
  #   run_tests = TRUE,
  # clear_ns_ANOVA='FALSE',
  # clear_ns_message='FALSE',
  # sample_id='sample_id',
  #  )
  # df_summary  <- results$summary
  # df_segments <- results$segments  
  # df_tests    <- results$tests
  # geom_segment(
  #   data = df_segments,
  #   aes(x = x, xend = xend, y = y, yend = yend),
  #   # linewidth = 0.8,
  #   inherit.aes = FALSE
  # ) +
  #   geom_text(
  #     data = df_tests,
  #     aes(
  #       x = label_position,
  #       y = label_value ,  
  #       label = sig_label
  #     ),
  #     inherit.aes = FALSE,
  #     size = 3,vjust=-.5
  #   )+
  #   geom_text(
  #     data = df_tests,
  #     aes(
  #       x = label_position,
  #       y = label_value ,  
  #       label = p_value_label
  #     ),
  #     inherit.aes = FALSE,
  #     size = 3,vjust=1.5
  #   )+
  # geom_errorbar(
  #   data = df_summary,
  #   aes(
  #     x = axis_name,
  #     ymin = mean_minus_sd,
  #     ymax = mean_plus_sd,
  #     #group = dodge column
  #   ),
  #   position = position_dodge(width = 0.8),
  #   width = 0.1, size = 1, inherit.aes = FALSE, alpha = 0.5
  # )+
  #   geom_errorbar(  # Mean segment
  #     data = df_summary,
  #     aes(
  #       x = axis_name,
  #       ymin = mean_value,
  #       ymax = mean_value,
  #       #group = dodge column
  #     ),
  #     position = position_dodge(width = 0.8),
  #     width = 0.4, size = 1.5, inherit.aes = FALSE, alpha = 0.3
  #   )+
  
  library(dplyr)
  library(tidyr)
  library(purrr)
  
  if (is.na(facet_columns[1])) {
    df$facet_dummy <- "none"
    facet_columns <- "facet_dummy"
  }
  
  axis_sym   <- sym(axis_column)
  value_sym  <- sym(value_column)
  facet_syms <- syms(facet_columns)
  
  
  
  axis_order_name <- paste0(axis_column, "_order")
  testing_order_name <- paste0(testing_col, "_order")
  
  # Order for axis_column based on first occurrence
  
  axis_order <- df %>%
    arrange(.data[[axis_column]]) %>%
    pull({{ axis_column }}) %>%
    unique()
  
  
  # Order for testing_col based on first occurrence
  
  testing_order <- df %>%
    arrange(.data[[testing_col]]) %>%
    pull({{ testing_col }}) %>%
    unique()
  
  # testing_levels <- setNames(seq_along(testing_order), testing_order)
  
  dodge_defined <- !is.null(dodge_column) && !is.na(dodge_column)
  
  if (dodge_defined) {
    dodge_sym <- sym(dodge_column)
    summary_group_cols <- c(facet_columns, axis_column, testing_col)
    test_across=c(facet_columns,axis_column)
  } else {
    summary_group_cols <- c(facet_columns, testing_col)
    dodge_width <- 0
    test_across=unique(c(facet_columns))
  }
  
 df_group_testing_order <- df %>%
    arrange(.data[[testing_col]]) %>%
    group_by(across(all_of(test_across))) %>%
    summarize(group_testing_order = list(unique(.data[[testing_col]]))) %>%
    ungroup() 
    
 df=df %>% 
   select(any_of(c(sample_id,test_across,testing_col,value_column))) %>% 
   distinct()
    
  
  df_summary <- df %>%
    group_by(across(all_of(summary_group_cols))) %>%
    summarise(
      mean_value = mean(.data[[value_column]], na.rm = TRUE),
      sd_value = sd(.data[[value_column]], na.rm = TRUE),
      n = sum(!is.na(.data[[value_column]])),
      mean_minus_sd = mean_value - sd_value,
      mean_plus_sd = mean_value + sd_value,
      max_value = max(.data[[value_column]], na.rm = TRUE),  # <-- added here
      .groups = "drop" )%>% 
    ungroup()
  
  df_wide <- df_summary %>%
    select(all_of(c(test_across, testing_col, 'max_value'))) %>%
    pivot_wider(
      names_from = all_of(testing_col),
      values_from = 'max_value'
    )
  
  
  # Get group-specific testing order
  df_group_testing_order <- df %>%
    arrange(.data[[testing_col]]) %>%
    group_by(across(all_of(test_across))) %>%
    summarize(group_testing_order = list(unique(.data[[testing_col]])), .groups = "drop")
  
  df_combs <- df %>%
    group_by(across(any_of(test_across))) %>%
    summarise(
      groups = list(na.omit(unique(.data[[testing_col]]))),
      .groups = "drop"
    ) %>%
    mutate(
      pairs = map(groups, ~ {
        if (length(.x) < 2) return(tibble(
          group1 = character(),
          group2 = character(),
          group1_level = integer(),
          group2_level = integer()
        ))
        
        combn(sort(.x), 2, simplify = FALSE) %>%
          map(~ {
            g1 <- .x[1]
            g2 <- .x[2]
            tibble(
              group1 = g1,
              group2 = g2,
              group1_level = which(testing_order == g1),
              group2_level = which(testing_order == g2)
            )
          }) %>%
          bind_rows()
      })
    ) %>%
    select(-groups) %>%
    unnest(pairs) %>%
    left_join(
      df %>%
        group_by(across(any_of(test_across)), !!sym(testing_col)) %>%
        summarise(group_values = list(.data[[value_column]]), .groups = "drop"),
      by = c(test_across, "group1" = testing_col)
    ) %>%
    rename(group1_values = group_values) %>%
    left_join(
      df %>%
        group_by(across(any_of(test_across)), !!sym(testing_col)) %>%
        summarise(group_values = list(.data[[value_column]]), .groups = "drop"),
      by = c(test_across, "group2" = testing_col)
    ) %>%
    rename(group2_values = group_values) %>% 
    left_join(df_group_testing_order) %>% 
    rowwise() %>%
    mutate(
      group1_level = which(group1 == group_testing_order),
      group2_level = which(group2 == group_testing_order)
    ) %>%
    ungroup()
  
  df_combs
  
  
  # Add axis level if dodge is defined (only one value per row so no pairwise comparison)
  if (dodge_defined) {
    df_combs <- df_combs %>%
      mutate(axis_level = match(.data[[axis_column]], axis_order))
  }
  
  # get max values and span size
  df_segments0 <- df_combs %>%
  #  group_by(across(any_of(test_across)))
  mutate(
    seg_min = group1_level,
    seg_max = group2_level,
    group_level_min = pmin(group1_level, group2_level),
    group_level_max = pmax(group1_level, group2_level),
    span_size = group_level_max - group_level_min
  ) %>%
    left_join(df_wide)%>% 
    rowwise() %>%
    mutate(
      max_value = max(group1_values,group2_values)) %>% 
# 
#   
#         unlist(cur_data()[testing_order[group_level_min:group_level_max]]),
#         na.rm = TRUE
#       )
#     ) %>%
    group_by(across(any_of(adj_y_max_columns))) %>% 
      mutate(maximum_value=max(max_value)) %>% 
    ungroup() %>% 
  mutate(

    value_adj = if (log) {
      2 * space_adj
    } else {
      value_adj = 0.05 * maximum_value * space_adj
    },
    seg_value = if (log) {
      max_value * value_adj * span_size * bracket_space_adj
    } else {
      max_value + value_adj * span_size * bracket_space_adj
    })
  
  # if (!dodge_defined) {
  
  # Arrange by span and group positions to set a hierarchy
  df_segments <- df_segments0 %>%
    arrange(span_size,seg_value) %>% 
    mutate(final_seg_value = seg_value)
  
    # Loop to resolve overlapping brackets
  for (i in seq_len(nrow(df_segments))) {
    for (j in seq_len(i - 1)) {
      # Test for horizontal overlap
      overlap <- !(df_segments$group_level_max[i] < df_segments$group_level_min[j] ||
                     df_segments$group_level_min[i] > df_segments$group_level_max[j])
      
      # Test for vertical proximity (too close)
      if(log){
        too_close <- abs(df_segments$final_seg_value[i]/df_segments$final_seg_value[j]) < df_segments$value_adj[i]
      }else{
        too_close <- abs(df_segments$final_seg_value[i] - df_segments$final_seg_value[j]) < df_segments$value_adj[i]
      }
      # If overlapping and too close, shift the current seg_value up
      if (overlap && too_close) {
        df_segments$final_seg_value[i] <- df_segments$final_seg_value[j] + df_segments$value_adj[i]
      }
    }
  }
  
  # Final segment height and tip_end position
  df_segments <- df_segments %>%
    mutate(
      seg_value = final_seg_value,
      tip_end = if (log) {
        seg_value/(value_adj * tip_adj* .6)
      } else {
        seg_value - (value_adj * tip_adj / 4)
      } ) %>%
    select(-final_seg_value)
  
  if (dodge_defined) {
    df_segments <- df_segments %>%
      mutate(
        seg_min=axis_level-dodge_width/4,
        seg_max=axis_level+dodge_width/4)
  }
  
  df_brackets_long <- df_segments %>%
    select(all_of(test_across), group1, group2, seg_min, seg_max, seg_value, tip_end) %>%
    pivot_longer(cols = c("seg_min", "seg_max"), names_to = "pos", values_to = "x_bracket") %>%
    mutate(
      part = ifelse(pos == "seg_min", "left", "right")
    ) %>%
    transmute(
      !!!syms(test_across),
      group1,
      group2,
      part,
      x = x_bracket,
      xend = x_bracket,
      y = tip_end,
      yend = seg_value
    ) %>%
    bind_rows(
      df_segments %>%
        transmute(
          !!!syms(test_across),
          group1,
          group2,
          part = "top",
          x = seg_min,
          xend = seg_max,
          y = seg_value,
          yend = seg_value
        )
    )
  # start signifcance testing
  
  test_results=ttest_results=final_results=NULL
  
  safe_test <- function(x, y) {
    tryCatch({
      test <- t.test(x, y)
      list(
        estimate = unname(test$estimate[[1]] - test$estimate[[2]]),
        statistic = unname(test$statistic),
        p.value = unname(test$p.value),
        conf.low = unname(test$conf.int[1]),
        conf.high = unname(test$conf.int[2])
      )
    }, error = function(e) {
      warning("Test failed: ", conditionMessage(e))
      list(
        estimate = NA_real_,
        statistic = NA_real_,
        p.value = NA_real_,
        conf.low = NA_real_,
        conf.high = NA_real_
      )
    })
  }
  
  library(dplyr)
  library(tidyr)
  library(broom)
  
  # Example variables (replace with your actual inputs)
  # df = your dataframe
  # test_across = vector of grouping columns (character vector)
  # testing_col = column name (string) to test on
  # value_column = column with values (string)
  
  if(run_tests){
  
  df_tests <- df %>%
    group_by(across(all_of(test_across))) %>%
    mutate(n_groups = n_distinct(.data[[testing_col]])) %>%
    ungroup()
  
  df_for_ANOVA <- df_tests %>% filter(n_groups > 2)
  
  final_results <- tibble() # default empty
  
  if (nrow(df_for_ANOVA) > 0) {
    qPrint('running ANova')
    anova_results <- df_for_ANOVA %>%
    #  mutate(axis_name = as.factor(axis_column)) %>% # mistake?
      mutate(!!axis_column := as.factor(!!sym(axis_column))) %>% 
      group_by(across(all_of(test_across))) %>%
      summarise(
        anova_result = list({
          n_groups <- n_distinct(.data[[testing_col]])
          all_n <- table(.data[[testing_col]])
          valid <- sum(all_n > 1) >= 2   # at least 2 groups with ≥2 replicates
          
          if (n_groups >= 2 && valid) {
            fit <- tryCatch(
              aov(stats::as.formula(paste(value_column, "~", testing_col)), data = cur_data()),
              error = function(e) NULL
            )
            if (!is.null(fit)) {
              res <- broom::tidy(fit)
              if (all(is.na(res$statistic))) {
                tibble(term = testing_col, df = NA_real_, statistic = 88, p.value = 88)
              } else {
                res
              }
            } else {
              tibble(term = testing_col, df = NA_real_, statistic = 77, p.value = 77)
            }
          } else {
            tibble(term = testing_col, df = NA_real_, statistic = 77, p.value = 77)
          }
        }),
        .groups = "drop"
      ) %>%
      unnest(anova_result)
    anova_results
    
    qPrint('running Tukeys')
    tukey_results <- df_for_ANOVA %>%
      filter(!is.nan(.data[[value_column]])) %>%
      group_by(across(all_of(test_across))) %>%
      reframe(
        tukey_result = {
          fit <- tryCatch(
            aov(stats::as.formula(paste(value_column, "~", testing_col)), data = cur_data()),
            error = function(e) NULL
          )
          if (!is.null(fit)) {
            tukey_df <- as.data.frame(TukeyHSD(fit)[[1]])
            colnames(tukey_df) <- c("estimate", "conf.low", "conf.high", "adj.p.value")
            tukey_df$term <- testing_col
            tukey_df$comparison <- rownames(tukey_df)
            rownames(tukey_df) <- NULL
            tukey_df
          } else {
            tibble(
              estimate = NA_real_, conf.low = NA_real_, conf.high = NA_real_, adj.p.value = NA_real_,
              term = testing_col, comparison = NA_character_
            )
          }
        }
      ) %>%
      unnest(tukey_result)
    
    
    df_residual=anova_results %>% 
      filter(term=='Residuals') %>%
      mutate(residual_df=df) %>% 
      select(any_of(test_across),residual_df) %>% 
      distinct()
    
    anova_join=anova_results%>%
      filter(!term=='Residuals') %>% 
      left_join(df_residual) %>% 
      mutate(anova.p.value = p.value) %>%
      mutate(anova_df=df)%>%
      select(any_of(test_across), anova.p.value,anova_df,residual_df)
    
    final_results <- tukey_results %>%
      left_join(anova_join, by = test_across) %>% 
      mutate(comparison2=comparison) %>% 
    separate(comparison2, into = c("group2", "group1"), sep = "-") %>% 
      left_join(df_combs) %>% 
      mutate(adjust_method='Tukey',
             test_type = 'Tukey') 
}
  
  df_for_ttest <- df_tests %>% filter(n_groups < 3)
  
  
  
  if (nrow(df_for_ttest) > 0) {
  
  ttest_results=df_for_ttest %>% 
    select(any_of(test_across)) %>% 
    left_join(df_combs) %>% 
    mutate(
      test_result = map2(group1_values, group2_values, safe_test)
    ) %>% 
    unnest_wider(test_result)%>%
    mutate(adj.p.value = p.adjust(p.value, method = adjust_method),
          adjust_method=adjust_method,
          test_type = 't-test') %>% 
    ungroup() %>% 
    mutate(
      significance = case_when(
        is.na(p.value)      ~ NA_character_,
        p.value < 0.001     ~ "***",
        p.value < 0.01      ~ "**",
        p.value < 0.05      ~ "*",
        TRUE                    ~ "ns"
      )
    ) %>% 
    mutate(anova.p.value=NA)
  }
  qPrint('joining tests')
  test_results1=bind_rows(ttest_results,final_results)%>%
  left_join(df_segments%>%select(any_of(c(summary_group_cols,'seg_value','seg_min','seg_max','group1','group2'))))%>%
    mutate(
      adj.significance = case_when(
        is.na(adj.p.value)      ~ NA_character_,
        adj.p.value < 0.001     ~ "***",
        adj.p.value < 0.01      ~ "**",
        adj.p.value < 0.05      ~ "*",
        TRUE                    ~ "ns"
      )
    )  %>% 
    mutate(
      label_position = (seg_min + seg_max) / 2,
      label_value = seg_value
    ) %>%
    select(-c(seg_min,seg_max,seg_value))%>%
    select(all_of(test_across), any_of(c('group1', 'group2','adj.p.value','adj.significance','adjust_method','p.value','significance',
           'estimate', 'statistic')), conf.low, conf.high,group1_values,group2_values,label_position,label_value,everything())%>%
    mutate(p_value_label = formatC(adj.p.value, format = "e", digits = 2)) %>% 
    mutate(sig_label = adj.significance) %>% 
    ungroup() %>% 
    mutate(
      sig_label = ifelse(is.na(anova.p.value), sig_label,
                         ifelse(anova.p.value > 1, "error", sig_label)),
      p_value_label = ifelse(is.na(anova.p.value), p_value_label,
                             ifelse(anova.p.value > 1, "error", p_value_label))
    ) %>% 
    ungroup()
  
  
  
  if( clear_ns_ANOVA){
    qPrint('clear_ns_ANOVA')
    df_ns_names=test_results1 %>% 
      filter(anova.p.value>=.05) %>% 
      select(any_of(test_across)) %>% 
      mutate(remove='yes') %>% 
      distinct()
 
    df_brackets_long=df_brackets_long %>% 
    left_join(df_ns_names) %>%
    filter(is.na(remove))
    
    test_results <- test_results1 %>% 
      left_join(df_ns_names) %>% 
      group_by(across(any_of(test_across))) %>% 
      mutate(
        label_position = ifelse(!is.na(remove), mean(label_position), label_position),
        label_value = ifelse(!is.na(remove), max(label_value), label_value),
        p_value_label = ifelse(!is.na(remove),as.character(round(anova.p.value, 2)), p_value_label),
        sig_label = ifelse(!is.na(remove), 'ANOVA ns', sig_label),
        p_value_label = ifelse(!is.na(remove) & clear_ns_message, '', p_value_label),
        sig_label = ifelse(!is.na(remove) & clear_ns_message, '', sig_label)
      ) %>%
      ungroup()
      
    df_summary
    names(df_brackets_long)
    names( test_results)
    
  }else{test_results=test_results1}
  }

  output <- list()
  # if ("summary" %in% return) output$summary <- df_summary
  # if ("segments" %in% return) output$segments <- df_brackets_long
  # if ("tests" %in% return) output$tests <- test_results
  output$summary <- df_summary
  output$segments <- df_brackets_long
  output$tests <- test_results
  return(output)
}
################################################################################
# end summary brackets
################################################################################
################################################################################
################################################################################
################################################################################
################################################################################
################################################################################
run_adonis <- function(formula, by = NULL) {
  set.seed(123)
  formula_string=paste('dist_matrix~',formula)
  formula_str <- as.formula(formula_string)
  print(formula_str)
  
  # Run adonis2
  res <- adonis2(formula_str, data = df_meta, permutations = 1000,by=by)
  res
  # Tidy results
  as.data.frame(res) %>%
    rownames_to_column(var = "Term") %>%
    rename(
      Df = Df,
      SumOfSqs = SumOfSqs,
      R2 = R2,
      F_value = F,
      p_value = `Pr(>F)`
    ) %>%
    mutate(formula=formula)%>%
    mutate(by=by)
}
################################################################################
run_permdisp <- function(dist_matrix, grouping_var) {
  set.seed(123)
  # grouping_var: string, e.g. "color_group"
  
  # Compute betadisper object
  bd <- betadisper(dist_matrix, group = df_meta[[grouping_var]])
  
  # Run permutation test
  perm_disp <- permutest(bd, permutations = 1000)
  
  # Extract table from result
  df <- as.data.frame(perm_disp$tab) %>%
    rownames_to_column(var = "Term") %>%
    mutate(grouping_var = grouping_var)
  
  return(df)
}


################################################################################
assign_palette <- function(vec) {
  # Example: print_palette_assignments(c("Clipper", "Field Control"))
  cat(sapply(seq_along(vec), function(i) {
    paste0("'", vec[i], "' = palette_common[", i, "]")
  }), sep = ",\n")
}
################################################################################
assign_default <- function(vec, default) {
  # Example: assign_default(c("A", "B", "C"), "#888888")
  unique_vals <- unique(vec)
  
  cat(sapply(unique_vals, function(v) {
    key <- if (is.numeric(v)) v else paste0("'", v, "'")
    val <- if (is.numeric(default)) default else paste0("'", default, "'")
    paste0(key, " = ", val)
  }), sep = ",\n")
}
################################################################################
build_palette <- function(color_vector) {
  # Example of use:
  # full_palette <- build_palette(c("blue", "red", "gold", "purple", "green", "gray"))
  
  # Get palette names and assign them to a list
  palettes <- list(
    blue = palette_blue,
    red = palette_red,
    gold = palette_gold,
    purple = palette_purple,
    green = palette_green,
    gray = palette_gray
  )
  
  # Number of shades (assuming all palettes have same length)
  n_shades <- length(palette_blue)
  
  # Create final palette by looping through shade levels
  out <- unlist(lapply(1:n_shades, function(i) {
    sapply(color_vector, function(col) palettes[[col]][i])
  }))
  
  return(out)
}
################################################################################
################################################################################
# Example of use:
# diagonal_palette(c("blue", "red", "gold", "purple", "green", "gray"))
diagonal_palette <- function(color_vector) {
  palettes <- list(
    blue = palette_blue,
    red = palette_red,
    gold = palette_gold,
    purple = palette_purple,
    green = palette_green,
    gray = palette_gray
  )
  
  n_colors <- length(color_vector)
  n_shades <- length(palette_blue)  # assuming consistent length
  
  out <- character(0)
  
  for (i in seq_len(n_shades)) {
    for (j in seq_along(color_vector)) {
      shade_level <- (7-(i + j)) %% n_shades + 1  # wrap around
      color_name <- color_vector[j]
      out <- c(out, palettes[[color_name]][shade_level])
    }
  }
  
  return(out)
}
################################################################################
# filter data set by group prevalence and relative abundan
# dfx_matrix includes df_matrix + 'sample_name'+grouping columns
################################################################################
filter_by_prevalence_and_abundance <- function(dfx_matrix, grouping_columns, minimum_prevalence, minimum_abundance) {
  #testing
  #dfx_matrix=dfx_matrix;grouping_columns=grouping_columns;minimum_prevalence=.9; minimum_abundance=.0001
  
  # Example usage:
  # filtered_df <- filter_by_prevalence_and_abundance(dfx_matrix,
  #                  grouping_columns = c("sample_type", "plant_type"),
  #                  minimum_prevalence = 0.9, minimum_abundance = 0.00001)
  
  # Split data by unique group combination
  
  grouped_list <- split(dfx_matrix, dfx_matrix[, grouping_columns], drop = TRUE)
  
  # Filter each group
  filtered_list <- lapply(grouped_list, function(group_df) {
    count_data <- group_df[, !(colnames(group_df) %in% c('sample_name',grouping_columns)), drop = FALSE]
    
    # 1. Prevalence filter: zero taxa not meeting threshold
    taxa_prevalence <- colSums(count_data > 0) / nrow(count_data)
    low_prev_taxa <- names(taxa_prevalence)[taxa_prevalence < minimum_prevalence]
    count_data[, low_prev_taxa] <- 0
    
    # 2. Relative abundance filter: zero values below threshold
    row_totals <- rowSums(count_data)
    rel_abundance <- sweep(count_data, 1, row_totals, FUN = "/")
    count_data[rel_abundance < minimum_abundance] <- 0
    
    # Return count data with group metadata
    cbind(group_df[, c('sample_name',grouping_columns), drop = FALSE], count_data)
  })
  
  # Combine all groups back together
  combined_filtered_df <- do.call(rbind, filtered_list) 
  rownames(combined_filtered_df) <- NULL
  # combined_filtered_df<-combined_filtered_df%>% 
  #   column_to_rownames(var='sample_name')
 # combined_filtered_df$sample_name <- rownames(combined_filtered_df)
#  rownames(combined_filtered_df) <- NULL
  
  return(combined_filtered_df)
}
################################################################################
################################################################################
################################################################################
combine_keep_top10 <- function(df = df_matrix, averaging_columns = c("location"), name_prefix = "Consolidated") {
  # Example usage:
  # combine_keep_top10(df_matrix, averaging_columns = c("location", "sample_type"))

  df_top10 <- df %>%
    # explode metadata from sample names
    xPlode_sample_name() %>%
    pivot_longer(
      cols = all_of(colnames(df)),
      names_to = "feature",
      values_to = "counts"
    ) %>%
    # per-sample totals
    group_by(sample_name) %>%
    mutate(sample_counts = sum(counts, na.rm = TRUE)) %>%
    ungroup() %>%
    # relative abundance
    mutate(rel_abun = counts / sample_counts) %>%
    # group-level mean (e.g. mean per location)
    group_by(across(all_of(averaging_columns)), feature) %>%
    mutate(group_average = mean(rel_abun, na.rm = TRUE)) %>%
    ungroup() %>%
    # overall mean (each group contributes equally)
    group_by(feature) %>%
    mutate(feature_average = mean(group_average, na.rm = TRUE)) %>%
    ungroup() %>% 
    distinct(feature,feature_average) %>% 
    arrange(desc(feature_average)) %>% 
    slice_head(n = 10)
    
  less_than <- min(round(df_top10$feature_average / 0.01, 1), na.rm = TRUE)
  consolidated_name <- paste0(name_prefix, " < ", less_than, "%")
  
  # Get top feature names
  top_features <- df_top10$feature
  
  # Split and recombine counts
  feature_names <- colnames(df)
  top_df <- df[, feature_names %in% top_features, drop = FALSE]
  other_df <- df[, !(feature_names %in% top_features), drop = FALSE]
  
  # Sum all low-abundance features into one column
  consolidated_counts <- rowSums(other_df, na.rm = TRUE)
  
  # Combine top features + consolidated column
  df_out <- cbind(top_df, consolidated_counts)
  colnames(df_out)[ncol(df_out)] <- consolidated_name
  
  return(df_out)
  
}


################################################################################
combine_low_abundance <- function(df = df_matrix, threshold = 0.01, name = 'Low_Abundance') {
  # Example usage:
  # combined_df <- combine_low_abundance(df_matrix, threshold = 0.01, name = "Other")
  
  df_rel <- df / rowSums(df, na.rm = TRUE)
  feature_means <- colMeans(df_rel, na.rm = TRUE)
  
  low_abundance_features <- names(feature_means[feature_means < threshold])
  high_abundance_features <- names(feature_means[feature_means >= threshold])
  
  df_return <- df_rel[, high_abundance_features, drop = FALSE]
  
  # Taxonomic name format for combined low-abundance group
  #combined_name <- paste0(c("k_", "p_", "c_", "o_", "f_", "g_"), name, collapse = ";")
  combined_name=name
  df_return[[combined_name]] <- rowSums(df_rel[, low_abundance_features, drop = FALSE], na.rm = TRUE)
  
  return(df_return)
}
################################################################################
combine_other <- function(df, patterns, starts_with = FALSE, ignore_case = TRUE, fun = sum) {
  # Example usage:
  # combine_other(df, patterns = c("Gene","score"), starts_with = FALSE)
  
  # build regex depending on starts_with
  regex_patterns <- if (starts_with) {
    paste0("^", patterns)   # anchor at beginning
  } else {
    patterns                 # anywhere in name
  }
  
  keep_idx <- grep(paste(regex_patterns, collapse = "|"), 
                   names(df), 
                   ignore.case = ignore_case)
  keep_cols <- names(df)[keep_idx]
  
  other_cols <- setdiff(names(df), keep_cols)
  
  df %>%
    mutate(
      Other = apply(across(all_of(other_cols)), 1, function(x) fun(x, na.rm = TRUE))
    ) %>%
    select(all_of(keep_cols), Other)
}


################################################################################
library(dplyr)

qSummary <- function(df, cols, groups = NULL) {
  
  cols <- rlang::syms(cols) # turn strings into symbols
  
  if (!is.null(groups)) {
    group_syms <- rlang::syms(groups)
    df <- df %>% group_by(!!!group_syms)
  }
  
  if (length(cols) == 1) {
    col <- cols[[1]]
    out <- df %>%
      summarise(
        mean = mean(!!col, na.rm = TRUE),
        sd   = sd(!!col, na.rm = TRUE),
        min  = min(!!col, na.rm = TRUE),
        max  = max(!!col, na.rm = TRUE),
        .groups = "drop"
      )
  } else {
    out <- df %>%
      summarise(
        across(
          .cols = !!!cols,
          .fns = list(
            mean = ~mean(.x, na.rm = TRUE),
            sd   = ~sd(.x, na.rm = TRUE),
            min  = ~min(.x, na.rm = TRUE),
            max  = ~max(.x, na.rm = TRUE)
          ),
          .names = "{.col}_{.fn}"
        ),
        .groups = "drop"
      )
  }
  
  return(out)
}


################################################################################
QC_range <- function(df, value_vec, grouping_vec, output_prefix = "QC_summary_") {
  # Example usage:
  # value_vec=c('ideal_score','total_counts')
  # grouping_vec=c('axis_name','facet_name')
  # QC_range(df=df2,value_vec,grouping_vec)
  
  # QC_range(df, value_vec = c("pH","moisture"), grouping_vec = c("Location","Treatment"))
  
  library(dplyr)
  library(gridExtra)
  library(patchwork)
  library(cowplot)
  
  value_vec    <- intersect(value_vec, colnames(df))
  grouping_vec <- intersect(grouping_vec, colnames(df))
  
  plots <- list()
  total_rows = 0
  
  for (val in value_vec) {
    summary_tbl <- df %>%
      group_by(across(all_of(grouping_vec))) %>%
      summarise(
        n    = sum(!is.na(.data[[val]])),
        min  = min(.data[[val]], na.rm = TRUE),
        max  = max(.data[[val]], na.rm = TRUE),
        mean = mean(.data[[val]], na.rm = TRUE),
        .groups = "drop"
      )
    
    # title grob rotated vertically
    title <- textGrob(paste("QC summary for", val),
                      gp = gpar(fontsize = 12, fontface = "bold"),
                      rot = 90,
                      just = "centre")
    title_plot <- ggdraw() + draw_grob(title)
    
    # table grob
    tbl_grob <- tableGrob(summary_tbl, rows = NULL, theme = ttheme_default(base_size = 10))
    tbl_plot <- ggdraw() + draw_grob(tbl_grob)
    
    # combine title (left) + table (right) side by side
    combined_side <- title_plot + tbl_plot + plot_layout(widths = c(1, 6))
    
    plots[[val]] <- combined_side
    total_rows = total_rows + nrow(summary_tbl)
  }
  
  # stack all tables vertically
  combined <- wrap_plots(plots, ncol = 1)
  
  grouping_name <- paste(grouping_vec, collapse = "_by_")
  filename <- paste0(output_prefix, grouping_name, ".pdf")
  
  ggsave(
    filename = filename,
    plot     = combined,
    width    = 8.5,
    height   = min(total_rows * .3, 49)
  )
}
################################################################################
################################################################################
################################################################################
add_tags <- function(plot,
                     tags,
                     x_values = 0.5,
                     y_values = 0.5,
                     color_values = "black",
                     size_values = 8,
                     fontface = "bold",
                     shape_values = 0,
                     shape_size_values = 2,
                     shape_color_values = "gray70",
                     alpha_values = 1,
                     grid = TRUE,
                     grid_major_by = 0.1,
                     grid_minor_by = 0.02,
                     grid_label_positions = c(0.3, 0.6)) {
  # Example:
  # add_tags(final_layout, tags = c("A","B"),
  #          x_values = c(0.2,0.8), y_values = 0.9)
  
  library(ggplot2)
  library(patchwork)
  
  n <- length(tags)
  
  # Invisible placeholder if shape_values == 0
  add_points='yes'
  if (length(shape_values) == 1 && shape_values == 0) {
    shape_values=1;alpha_values=0
  }
  
  # Helper for recycling vectors
  recycle_to <- function(x, n) rep(x, length.out = n)
  x_values           <- recycle_to(x_values, n)
  y_values           <- recycle_to(y_values, n)
  color_values       <- recycle_to(color_values, n)
  size_values        <- recycle_to(size_values, n)
  shape_values       <- recycle_to(shape_values, n)
  shape_size_values  <- recycle_to(shape_size_values, n)
  shape_color_values <- recycle_to(shape_color_values, n)
  alpha_values       <- recycle_to(alpha_values, n)
  
  # Tag and optional points
  
  tag_layer <- ggplot()+
    geom_point(aes(x = x_values, y = y_values),
               shape = shape_values,
               alpha = alpha_values,
               size = shape_size_values,
               color = ifelse(shape_values %in% 21:25,color_values, shape_color_values),
               fill = ifelse(shape_values %in% 21:25, shape_color_values, NA))+
    geom_text(aes(x = x_values, y = y_values, label = tags),
              color = color_values,
              size = size_values,
              fontface = fontface,
              vjust = 0.5, hjust = 0.5) +
    coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) +
    theme_void()
  
  # Optional grid overlay
  if (grid) {
    overlay=tag_layer +
      geom_vline(xintercept = seq(0, 1, by = grid_major_by),
                 color = "gray30", linewidth = 1, alpha = 0.3) +
      geom_vline(xintercept = seq(0, 1, by = grid_major_by/10),
                 color = "gray30", linewidth = .5, alpha = 0.5) +
      geom_vline(xintercept = seq(0, 1, by = grid_minor_by/10),
                 color = "black", linewidth = 0.2, alpha = 0.7) +


      
      geom_vline(xintercept = .5,color = "navy", linewidth = 0.6, alpha = 1,linetype='dashed') +
      
      geom_hline(yintercept = seq(0, 1, by = grid_major_by),
                 color = "gray30", linewidth = 1, alpha = 0.3) +
      geom_hline(yintercept = seq(0, 1, by = grid_major_by/10),
                 color = "gray30", linewidth = .5, alpha = 0.5) +
      geom_hline(yintercept = seq(0, 1, by = grid_minor_by/10),
                 color = "black", linewidth = 0.2, alpha = 0.7) +
      geom_hline(yintercept = .5,color = "navy", linewidth = 0.6, alpha = 1,linetype='dashed') +
      
      coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) +
      theme_void()
    
  } else {
    overlay <- tag_layer
  }
  
  final_plot <- wrap_elements(full = plot) +
    inset_element(overlay,
                  left = 0, bottom = 0,
                  right = 1, top = 1,
                  align_to = "full")
  
  return(final_plot)
}







################################################################################
cite_R <- function(libs = NULL, file_name = "R_package_citations.txt") {
  # Example:
  # cite_R()                      # uses default package list
  # cite_R(c("vegan", "ggplot2")) # custom list
  
  if (is.null(libs)) {
    libs <- c(
      "base", "tidyverse", "ggplot2", "seqinr", "vegan", "gridExtra",
      "compositions", "ggh4x", "scales", "grid", "ggtext", "patchwork"
    )
  }
  
  # Write clean citations to file
  cat("", file = file_name)  # clear existing file
  for (pkg in libs) {
    cit <- capture.output(citation(pkg))
    cutoff <- grep("A BibTeX entry", cit)
    if (length(cutoff) > 0) cit <- cit[1:(cutoff[1] - 1)]
    
    cat(
      "\n#############################################\n",
      "Citation for", pkg, "\n",
      "#############################################\n",
      file = file_name, append = TRUE
    )
    cat(paste(cit, collapse = "\n"), "\n\n", file = file_name, append = TRUE)
  }
  
  # Read and print file content after writing
  cat("\n✅ All citations saved to:", normalizePath(file_name), "\n\n")
  cat(readLines(file_name), sep = "\n")
}

# Example use:
# cite_R()
# cite_R(c("vegan", "ggplot2"))

################################################################################

################################################################################
################################################################################

################################################################################
################################################################################

################################################################################
################################################################################

################################################################################
################################################################################
qPrint('# adding stuff for scripts')
################################################################################
qPrint('# palettes')
################################################################################

color_vector=c('blue','red','gold','purple','green','gray')

# Define color groups
#palette_gray <- (c('#BBBBBB', '#999999', '#777777', '#555555','#333333'))
'gray80'
palette_gray <- (c('#EEEEEE', '#C0C0C0', '#A0A0A0', '#606060','#333333'))
palette_green <- (c('#D2EDB2', '#89C189', '#60A740', '#107810', '#004B00'))
palette_gold  <- (c('#FFDA65', '#FFCB25', '#DAA520', '#A37B18', '#7D6220'))
palette_purple <- (c('#D2AEFA', '#A267E8', '#7A1FD2', '#5B17A1', '#3C1070'))
palette_red <- (c('#FFCCCC', '#E47C7C', '#C94141', '#993333', '#6A2B2B'))
palette_blue <- (c('#C8D6FF', '#92AEFF', '#5C86FF', '#3A62BE', '#20407F'))

# palette_common <- build_palette(color_vector)
# palette_common <- diagonal_palette(color_vector)
palette_common=c(palette_blue[5],palette_red[4],palette_gold[3],palette_purple[2],palette_green[3],palette_gray[4],
                 palette_blue[3],palette_red[2],palette_gold[5],palette_purple[4],palette_green[5],palette_gray[2],
                 palette_blue[1],palette_red[3],palette_gold[4],palette_purple[5],palette_green[4],palette_gray[3],
                 palette_blue[2],palette_red[1],palette_gold[2],palette_purple[1],palette_green[2],palette_gray[1],
                 palette_blue[4],palette_red[5],palette_gold[1],palette_purple[3],palette_green[1],palette_gray[5])
palette(palette_common)

palette_common
#'#C3BF17'
# View result
pc=c( '#20407F','#993333','#DAA520','#A267E8','#D2EDB2','#1A1A1A',
      '#3A62BE','#C94141','#E2E21C','#D2AEFA','#004B00','#606060',
      '#5C86FF','#E47C7C','#EFEF81','#3C1070','#107810','#888888',
      '#92AEFF','#FFCCCC','#7D6220','#5B17A1','#60A740','#B0B0B0',
      '#C8D6FF','#6A2B2B','#A37B18','#7A1FD2','#89C189','#D8D8D8' )




palette_gradient=c( '#20407F','#5B17A1','#C94141','#DAA520','#E2E21C')
#F0D88F
palette_gradient <- c(
  "#1B2ACC",  # Vivid dark blue
  "#9137CB",  # Medium bright purple
  "#D62728",  # Bright red (colorblind-friendly)
  "#FF7F0E",  # Bright orange (colorblind-friendly)
  "#FFD700"   # Gold (bright, more colorblind-safe than pale yellow)
)
palette_gradient2=palette_gradient[c(1,3)]

palette_helper_color=c(          
  'gray1'=palette_gray[1],
  'gray1'=palette_gray[2],
  'gray3'=palette_gray[3],
  'ns'=palette_gray[2],
  'sig'=palette_red[3],
  '*'=palette_red[3],
  '**'=palette_red[3],
  '***'=palette_red[3],
  '****'=palette_red[3],
  "Archaea" = palette_red[3],
  "Bacteria" = palette_blue[5],
  "Eukaryote"=palette_green[5],
  "unknown"=palette_gray[3],
  is.na=palette_gray[1],
  'white'='white',
  'black'='black',
  'default'='white')

palette_helper_label=c(          
  '*'='*',
  '**'='**',
  '***'='***',
  '****'='****',
  'ns'='ns',
  'sig'='sig',
  
  'white'='white',
                                 'gray1'='gray1',
                                 'gray2'='gray2',
                                 'gray3'='gray3',
                                 'black'='black',
                                 'default'='white')



################################################################################
qPrint('# variables')
################################################################################
current_date <- format(Sys.Date(), "%Y%m%d")

################################################################################
# stat_count(
#   aes(x=bar_color,
#       
#       label = after_stat(paste0("n = ", count))
#   ),
#   inherit.aes = FALSE,
#   geom = "text",
#   vjust = 0,
#   fontface = "bold",
#   size = 3.5
# )


# # Save the ggplot object (not an image)
# saveRDS(my_plot, file = "my_plot.rds")
# 
# # Later or in another session...
# reloaded_plot <- readRDS("my_plot.rds")

################################################################################
# Example usage:
# create_directory("data_tables/filtered_matrices")


#slice(chull(NMDS1, NMDS2))
#getAnywhere(ancombc)
