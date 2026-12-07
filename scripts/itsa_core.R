# itsa analysis
fit_itsa <- function(d) {
 stopifnot(all(c('year','value','post') %in% names(d)),!anyDuplicated(d$year),
           all(diff(d$year)==1))

 fit <- its.analysis::itsa.model(data=d,time='year',depvar='value',
   interrupt_var='post',bootstrap=FALSE,no.plots=TRUE,print=FALSE)
 dm <- fit$data

 old <- options(contrasts=c('contr.sum','contr.poly'));on.exit(options(old))
 tab <- car::Anova(stats::aov(depvar~.,data=dm),type=2)
 dm$interrupt_var <- factor(dm$interrupt_var,levels=c('0','1'))
 contrasts(dm$interrupt_var) <- contr.treatment(2)
 model <- lm(depvar~.,data=dm)
 ct <- summary(model)$coefficients
 values <- c(delta=ct['interrupt_var2','Estimate'],delta_se=ct['interrupt_var2','Std. Error'],
   delta_t_p=ct['interrupt_var2','Pr(>|t|)'],rho=ct['lag_depvar','Estimate'],
   F=tab['interrupt_var','F value'],p=tab['interrupt_var','Pr(>F)'],
   df1=tab['interrupt_var','Df'],df2=tab['Residuals','Df'])
 if(!all(is.finite(values))) stop('Non-finite model estimate or test')
 stopifnot(abs(values['p']-values['delta_t_p'])<1e-8)
 stopifnot(abs(values['p']-fit$aov.result['interrupt_var','Pr(>F)'])<=.000051)
 keep <- complete.cases(d[,c('value','post')],c(NA,head(d$value,-1)))
 stopifnot(sum(keep)==nrow(fit$data))
 fit$years <- d$year[keep]
 fit$statistics <- values
 fit
}
