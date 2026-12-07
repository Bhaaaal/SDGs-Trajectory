# Run the full analysis.
analyze_data <- function() {
  cutoff <- cfg$its$cutoff
  years <- seq.int(cutoff-cfg$its$h_before,cutoff+cfg$its$h_after)
  raw <- inputs$sdg
  clean <- raw
  names(clean)[names(clean)=='Year'] <- 'year'
  names(clean)[names(clean)=='SDGtotal'] <- 'SDGIndex'
  clean <- clean_scores(clean,cfg$sdg_cols_full)
  even <- calculate_ES(raw)
  net <- density_window(raw,window_size=cfg$window)

  countries <- stringi::stri_sort(unique(clean$Country),locale='en_US')
  base <- expand.grid(metric=c(cfg$sdg_cols_full,'Evenness','Positive_Density','Negative_Density'),Country=countries,stringsAsFactors=FALSE)[,c('Country','metric')]
  series <- lapply(seq_len(nrow(base)),function(i) {
   country <- base$Country[i]; metric <- base$metric[i]
   if(metric=='Evenness') {
    d <- even[even$Country==country,];time <- d$Year;y <- d$Evenness_Index
   } else if(metric %in% c('Positive_Density','Negative_Density')) {
    d <- net[net$Country==country,];time <- d$Window_Center;y <- d[[metric]]
   } else {d <- clean[clean$Country==country,];time <- d$year;y <- d[[metric]]}
   d <- data.frame(year=as.numeric(time),value=as.numeric(y))
   d <- d[d$year %in% years,];d <- d[order(d$year),]

   # Preserve annual rows and NA values.
   d <- merge(data.frame(year=years),d,by='year',all.x=TRUE,sort=TRUE)
   d$post <- factor(as.integer(d$year>=cutoff),levels=0:1)
   d
  })
  world_fits <- list()
  fit_one <- function(i) {
   d <- series[[i]];keep <- is.finite(d$value) & is.finite(c(NA,head(d$value,-1)))
   ans <- data.frame(row_id=i,n_input=sum(is.finite(d$value)),n_effective=sum(keep),
    n_pre=sum(keep & d$year<cutoff),n_post=sum(keep & d$year>=cutoff),
    delta=NA_real_,delta_se=NA_real_,delta_t_p=NA_real_,rho=NA_real_,F=NA_real_,p=NA_real_,df1=NA_real_,df2=NA_real_,
    shapiro_p=NA_real_,levene_p=NA_real_,autocorrelation=NA_character_,diagnostics=NA_character_,
    warnings='',error='',status='failed')
   warn <- character()
   fit <- tryCatch(withCallingHandlers({
    fit_itsa(d)
   },warning=function(w){warn <<- c(warn,conditionMessage(w))}),
   error=function(e)e)
   ans$warnings <- paste(unique(warn),collapse=' | ')
   if(inherits(fit,'error')) {ans$error <- conditionMessage(fit);return(ans)}
   for(k in names(fit$statistics)) ans[[k]] <- unname(fit$statistics[k])
   ans$shapiro_p <- fit$shapiro.test
   ans$levene_p <- fit$levenes.test
   ans$autocorrelation <- fit$autcorr
   ans$diagnostics <- fit$post_sums
   ans$status <- 'ok'
   if(base$Country[i]=='World') world_fits[[base$metric[i]]] <<- fit
   ans
  }

  set.seed(20261122L)
  tests <- bind_rows(lapply(seq_len(nrow(base)),fit_one))
  result <- bind_cols(base,select(tests,-row_id))
  factors <- inputs$factors
  result$direction <- ifelse(result$status!='ok',99,ifelse(result$p<cfg$analysis$alpha,sign(result$delta),0))
  result$improvement <- ifelse(result$direction==99,NA,result$direction*ifelse(result$metric=='Negative_Density',-1,1))
  result$classification <- ifelse(is.na(result$improvement),'Unresolved',ifelse(result$improvement==1,'Improved',ifelse(result$improvement== -1,'Deteriorated','No significant change')))
  counts <- result %>% filter(grepl('^SDG[0-9]+$',metric)) %>% group_by(Country) %>% summarise(N1=sum(improvement==1,na.rm=TRUE),N_evaluable=sum(!is.na(improvement)),N_unresolved=sum(is.na(improvement)),.groups='drop')
  reg <- fit_standardized_lm(merge(factors,counts,by='Country'),'N1',cfg$independent_vars)
  vif <- car::vif(reg$model)
  stage <- analyze_stages(raw)
  expectation <- evaluate_progress(raw,stage)
  list(raw=raw, clean=clean, even=even, network=net, fits=world_fits,
       classified=result, counts=counts,
       table1=data.frame(Variable=rownames(reg$coefficients),reg$coefficients,check.names=FALSE),
       vif=data.frame(Variable=names(vif),VIF=as.numeric(vif)),
       stage=stage, expectation=expectation)
}
