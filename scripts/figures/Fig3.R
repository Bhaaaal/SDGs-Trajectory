# Prepare Figure 3 data and statistical tests.
prepare_fig3_data <- function(analysis) {
  d <- analysis$stage$data
  stage_key <- c(Stage2='Prioritized',Stage3='Systemic',Stage1='Targeted',Stage7='Protective')
  d$Stage <- unname(stage_key[d$stage])
  reason <- ifelse(is.na(d$Stage),'Other action quadrant',
            ifelse(is.na(d$Income) | !d$Income %in% cfg$income_levels,'Missing income classification',
            ifelse(!is.finite(d$delta),'Missing relative importance',
            ifelse(!d$SDG %in% cfg$sdg_levels,'Unknown SDG',''))))
  excluded <- d[reason!='',]; excluded$reason <- reason[reason!='']
  dat <- d[reason=='',] %>% mutate(Stage=factor(Stage,levels=cfg$stage_levels),
      Income=factor(Income,levels=cfg$income_levels),SDG=factor(SDG,levels=cfg$sdg_levels))
  counts <- dat %>% group_by(Stage,Income,SDG) %>%
    summarise(n_country=n_distinct(Country),.groups='drop') %>%
    tidyr::complete(Stage,Income,SDG,fill=list(n_country=0L)) %>% mutate(eligible=n_country>=5)
  valid <- dat %>% inner_join(counts %>% filter(eligible) %>% select(Stage,Income,SDG),
                             by=c('Stage','Income','SDG'))
  small <- dat %>% anti_join(counts %>% filter(eligible) %>% select(Stage,Income,SDG),
                             by=c('Stage','Income','SDG'))
  small <- as.data.frame(small); small$reason <- 'Fewer than 5 countries for Stage/Income/SDG'
  excluded <- dplyr::bind_rows(excluded,small)
  kw <- letters <- dunn <- list()
  for(stage in cfg$stage_levels) for(income in cfg$income_levels) {
    panel <- valid[valid$Stage==stage & valid$Income==income,]
    result <- compare_delta(panel)
    tag <- function(z) {
      if(!nrow(z)) return(NULL)
      cbind(data.frame(Stage=stage,Income=income),as.data.frame(z))
    }
    kw[[length(kw)+1]] <- tag(result$kw)
    if(nrow(result$letters)) letters[[length(letters)+1]] <- tag(result$letters)
    if(nrow(result$dunn)) dunn[[length(dunn)+1]] <- tag(result$dunn)
  }
  kw <- bind_rows(kw); letters <- bind_rows(letters); dunn <- bind_rows(dunn)
  summary <- valid %>% group_by(Stage,Income,SDG) %>%
    summarise(n_country=n_distinct(Country),median=median(delta),mean=mean(delta),
              q25=quantile(delta,.25),q75=quantile(delta,.75),.groups='drop')
  list(valid=valid,excluded=excluded,counts=counts,kw=kw,letters=letters,dunn=dunn,summary=summary)
}

# Build Figure 3.
build_fig3 <- function(data,cfg) {
  rows <- c(Prioritized='a  Prioritized\nadvancement',Systemic='b  Systemic\ntransformation',
            Targeted='c  Targeted\ncatch-up',Protective='d  Protective\nmaintenance')
  cols <- c('Low income'='Low income','Lower middle income'='Lower-middle income',
            'Upper middle income'='Upper-middle income','High income'='High income')
  colors <- setNames(cfg$sdg_colors_17,cfg$sdg_goals)
  ranges <- data$valid %>% group_by(Stage,Income) %>% summarise(top=max(delta),.groups='drop') %>%
    mutate(top=pmax(top,1),y_limit=top*1.18)
  significant_panels <- data$kw %>% filter(is.finite(p),p < .10) %>%
    select(Stage,Income)
  letters <- data$letters %>% semi_join(significant_panels,by=c('Stage','Income')) %>%
    left_join(ranges,by=c('Stage','Income'))
  frame <- expand.grid(Stage=cfg$stage_levels,Income=cfg$income_levels) %>% left_join(ranges,by=c('Stage','Income'))
  frame$y_limit[is.na(frame$y_limit)] <- 1
  factorize <- function(d) d %>% mutate(Stage=factor(Stage,levels=cfg$stage_levels),
                                        Income=factor(Income,levels=cfg$income_levels))
  letters <- factorize(letters); frame <- factorize(frame)
  kw_labels <- factorize(data$kw) %>%
    mutate(label=ifelse(p < .01,'***',ifelse(p < .05,'**',ifelse(p < .10,'*','ns'))))
  stage_titles <- c(Prioritized='a  Prioritized advancement',
                    Systemic='b  Systemic transformation',
                    Targeted='c  Targeted catch-up',
                    Protective='d  Protective maintenance')
  stage_lab <- data.frame(
    Stage=factor(cfg$stage_levels,levels=cfg$stage_levels),
    Income=factor(cfg$income_levels[1],levels=cfg$income_levels),
    label=unname(stage_titles[cfg$stage_levels]),
    x=0.45, stringsAsFactors=FALSE)
  ggplot(data$valid,aes(SDG,delta,fill=SDG)) +
    geom_blank(data=frame,aes(x='SDG1',y=y_limit),inherit.aes=FALSE) +
    geom_blank(data=frame,aes(x='SDG1',y=0),inherit.aes=FALSE) +
    geom_boxplot(width=.65,linewidth=.22,colour='black',outlier.shape=16,
                 outlier.size=.42,outlier.alpha=.75) +
    geom_text(data=kw_labels,aes(x=.65,y=0,label=label,
              vjust=ifelse(label=='ns',-.30,-.05)),inherit.aes=FALSE,
              hjust=0,size=2.1,colour='black') +
    geom_text(data=letters,aes(x=SDG,y=Inf,label=letter),inherit.aes=FALSE,
              vjust=1.2,size=1.2,fontface='plain',colour='black',na.rm=TRUE) +
    geom_text(data=stage_lab,aes(x=x,y=Inf,label=substr(label,1,1)),inherit.aes=FALSE,
              hjust=0,vjust=-.85,size=7/ggplot2::.pt,fontface='bold',colour='black') +
    geom_text(data=stage_lab,aes(x=x+1.2,y=Inf,label=substring(label,4)),inherit.aes=FALSE,
              hjust=0,vjust=-.99,size=6/ggplot2::.pt,fontface='bold',colour='black') +
    facet_wrap(vars(Stage,Income),ncol=4,scales='free_y',drop=FALSE,strip.position='bottom',
               axes='all_x',axis.labels='all_x',
               labeller=function(labels) list(unname(cols[as.character(labels$Income)]))) +
    scale_fill_manual(values=colors,drop=FALSE) +
    scale_x_discrete(limits=cfg$sdg_levels,labels=as.character(1:17),drop=FALSE) +
    scale_y_continuous(expand=expansion(mult=c(0,0))) +
    coord_cartesian(clip='off') +
    labs(x=NULL,y=NULL) +
    theme_bw(base_size=7,base_family='Arial') +
    theme(legend.position='none',panel.grid=element_blank(),
      text=element_text(colour='black'),
      panel.border=element_rect(colour='black',linewidth=.22,fill=NA),
      axis.ticks=element_blank(),
      axis.ticks.length=grid::unit(0,'pt'),
      strip.background=element_blank(),strip.placement='outside',
      strip.text.x=element_text(size=6,face='plain',colour='black',margin=margin(t=0)),
      strip.switch.pad.wrap=grid::unit(0,'pt'),
      strip.text.y=element_blank(),
      axis.text.x=element_text(size=7*.62,colour='black',margin=margin(t=1.5)),
      axis.text.y=element_text(size=7*.62,colour='black',margin=margin(r=1.5)),
      axis.title=element_text(size=7,colour='black'),
      axis.title.y=element_text(size=6,margin=margin(r=3)),
      panel.spacing.x=grid::unit(4,'pt'),panel.spacing.y=grid::unit(13,'pt'),
      plot.margin=margin(15,5,4,4))
}

# Arrange and save Figure 3.
render_fig3 <- function(analysis) {
  out <- cfg$analysis$out_dir
  dir.create(out,recursive=TRUE,showWarnings=FALSE)
  source('scripts/figures/FigureStyle.R',local=TRUE)
  data <- prepare_fig3_data(analysis)
  p <- build_fig3(data,cfg)
  target_pt <- round(170/25.4*72)
  target_width_in <- target_pt/72
  panel_aspect <- 155/270
  fit_grob <- function(panel_w) {
    measure_file <- if(.Platform$OS.type=='windows') 'NUL' else '/dev/null'
    cairo_pdf(measure_file,width=16,height=10,family='Arial')
    g <- ggplotGrob(p)
    strips <- which(grepl('^strip-b',g$layout$name))
    upper <- strips[g$layout$t[strips] < max(g$layout$t[strips])]
    for(i in upper) g$grobs[[i]] <- grid::nullGrob()
    g$heights[unique(g$layout$t[upper])] <- grid::unit(0,'pt')
    panels <- g$layout[grepl('^panel-',g$layout$name),]
    g$widths[unique(panels$l)] <- grid::unit(panel_w,'in')
    g$heights[unique(panels$t)] <- grid::unit(panel_w*panel_aspect,'in')
    w <- grid::convertWidth(sum(g$widths),'in',valueOnly=TRUE)
    h <- grid::convertHeight(sum(g$heights),'in',valueOnly=TRUE)
    invisible(dev.off())
    list(grob=g,width=w,height=h,n_col=length(unique(panels$l)),n_row=length(unique(panels$t)))
  }
  probe <- fit_grob(1)
  panel_width <- (target_width_in - (probe$width - probe$n_col)) / probe$n_col
  fit <- fit_grob(panel_width)
  delta <- (target_width_in - fit$width) / fit$n_col
  if (abs(delta) > 0.001) { panel_width <- panel_width + delta; fit <- fit_grob(panel_width) }
  panel_height <- panel_width*panel_aspect
  g <- fit$grob; width <- fit$width; height <- fit$height
  ggsave(file.path(out,'Fig3.png'),g,device=ragg::agg_png,width=width,height=height,units='in',dpi=figure_style$dpi,bg='white')
}
