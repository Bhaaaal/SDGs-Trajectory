# Prepare Figure 1 data.
prepare_fig1_itsa <- function(analysis) {
  results <- analysis$classified
  counts <- analysis$counts
  maps <- merge(subset(counts,Country!='World'),inputs$country_crosswalk,by='Country',all.x=TRUE)
  index <- subset(results,metric=='SDGIndex')
  maps$SDGIndex_IF <- index$improvement[match(maps$Country,index$Country)]
  maps$SDGIndex_improved <- maps$SDGIndex_IF %in% 1
  fields <- c(evenness='Evenness',synergy='Positive_Density',tradeoff='Negative_Density')
  for(field in names(fields)) {
    z <- results[results$metric==fields[[field]],]
    ix <- match(maps$Country,z$Country)
    maps[[field]] <- z$classification[ix]
    maps[[field]][maps[[field]]=='Unresolved'] <- 'Not estimable'
    maps[[paste0(field,'_raw_IF')]] <- z$direction[ix]
  }
  sw <- subset(analysis$clean,Country=='World')
  obs <- do.call(rbind,lapply(c('SDGIndex',paste0('SDG',1:17)),function(m) data.frame(metric=m,year=sw$year,value=sw[[m]])))
  ew <- subset(analysis$even,Country=='World')
  nw <- subset(analysis$network,Country=='World')
  obs <- rbind(obs,data.frame(metric='evenness',year=ew$Year,value=ew$Evenness_Index),data.frame(metric='synergy',year=nw$Window_Center,value=nw$Positive_Density),data.frame(metric='tradeoff',year=nw$Window_Center,value=nw$Negative_Density))
  effects <- subset(results,Country=='World')
  effects$metric <- ifelse(effects$metric %in% fields,names(fields)[match(effects$metric,fields)],effects$metric)
  predictions <- lapply(seq_len(nrow(effects)),function(j) {
    metric <- effects$metric[j]
    original <- if(metric %in% names(fields)) fields[[metric]] else metric
    fit <- analysis$fits[[original]]
    dm <- fit$data
    dm$interrupt_var <- factor(dm$interrupt_var,levels=c('0','1'))
    contrasts(dm$interrupt_var) <- contr.treatment(2)
    model <- lm(depvar~.,data=dm)
    years <- fit$years
    data.frame(metric=metric,year=years,segment=ifelse(years<2016,'pre','post'),fit=as.numeric(fitted(model)))
  })
  pred <- do.call(rbind,predictions)
  list(obs=obs,pred=pred,effects=effects,maps=maps)
}

# Draw and save Figure 1.
render_fig1 <- function(analysis) {
  out <- cfg$analysis$out_dir
  dir.create(out,recursive=TRUE,showWarnings=FALSE)
  source('scripts/figures/FigureStyle.R',local=TRUE)

  FIG_MM <- new.env(parent = emptyenv())

  panel_region <- function(rect, mar = c(0,0,0,0)) {
    par(fig = c(rect[1]/FIG_MM$W, rect[2]/FIG_MM$W,
                rect[3]/FIG_MM$H, rect[4]/FIG_MM$H),
        mar = mar, new = TRUE, xaxs = 'i', yaxs = 'i')
  }

  p_label <- function(x) if(is.na(x)) 'NA' else if(x<.001) '<0.001' else sprintf('=%.3f',x)

  draw_trajectory <- function(data,metric,rect,color,cut,title,inset=FALSE,style,label_top=FALSE) {
    if(inset) {
      panel_region(rect, c(1.45,1.75,0.95,0.25))
    } else {
      panel_region(rect, style$traj_mar)
    }
    d <- data$obs[data$obs$metric==metric,]; p <- data$pred[data$pred$metric==metric,]
    ef <- data$effects[data$effects$metric==metric,]
    yr <- range(c(d$value,p$fit),na.rm=TRUE); span <- diff(yr)
    yr <- yr+c(-.30,.08)*span
    xs <- range(d$year,na.rm=TRUE)
    plot(d$year,d$value,type='n',xlim=xs,ylim=yr,axes=FALSE,xlab='',ylab='',xaxs='i',yaxs='i')
    rect(par('usr')[1],par('usr')[3],par('usr')[2],par('usr')[4],col='white',border=NA)
    xat <- if(inset) sort(unique(c(xs[1],cut[cut >= xs[1] & cut <= xs[2]],xs[2]))) else
      seq(2000,5*floor(xs[2]/5),by=5)

    axis(1,at=xat,cex.axis=if(inset).60 else .62,gap.axis=-1,
         tck=-.03,mgp=c(if(inset).45 else .75,if(inset).05 else .16,0),lwd=style$hatch_lwd,
         col='black',col.axis='black')
    yat <- if(inset) pretty(range(d$value,na.rm=TRUE),2) else {
      endpoints <- range(pretty(range(d$value,na.rm=TRUE),n=2))
      seq(endpoints[1],endpoints[2],length.out=3)
    }
    if(!inset) {
      yr <- range(c(yr,yat)); par(usr=c(xs,yr))
    }
    axis(2,at=yat,las=1,
         cex.axis=if(inset).72 else .62,tck=-.03,mgp=c(if(inset).45 else .75,if(inset).10 else .18,0),
         lwd=style$hatch_lwd,col='black',col.axis='black')
    box(lwd=style$hatch_lwd,col='#555555')
    abline(v=cut,lty=2,lwd=style$hatch_lwd,col='#444444')
    points(d$year,d$value,pch=16,cex=if(inset).30 else .42,col=adjustcolor(color,.35))

    wy <- FIG_MM$years
    for(s in c('pre','post')) {
      in_seg <- if(s=='pre') d$year < cut else d$year >= cut
      in_seg <- in_seg & d$year >= min(wy) & d$year <= max(wy)
      dd <- d[in_seg & is.finite(d$value),]
      if(nrow(dd)<2) next
      lf <- stats::lm(value~year,data=dd)
      seg <- if(s=='pre') c(min(wy),cut-1) else c(cut,max(wy))
      lines(seg,stats::predict(lf,data.frame(year=seg)),col=color,lwd=if(inset).8 else 1.0)
    }
    title(main=title,cex.main=if(inset).80 else (.95-1/style$ps),font.main=1,col.main='black',line=.2)
    label <- if(!is.finite(ef$delta) || !is.finite(ef$p)) 'Not estimable' else
      sprintf('\u03b4 = %.2f\np %s', ef$delta, p_label(ef$p))
    if(label_top) {
      text(par('usr')[1]+.03*diff(par('usr')[1:2]),yr[2]-.04*diff(yr),label,
           adj=c(0,1),cex=if(inset).62 else .60,col='black')
    } else {
      text(par('usr')[2]-.03*diff(par('usr')[1:2]),yr[1]+.04*diff(yr),label,
           adj=c(1,0),cex=if(inset).62 else .60,col='black')
    }

  }

  draw_polygon_hatch <- function(geometry,color,density,cross=FALSE,lwd=0.34) {
    if(!length(geometry)) return(invisible(NULL))
    rings <- unlist(unlist(geometry,recursive=FALSE),recursive=FALSE)
    xy <- do.call(rbind,rings)
    path <- grid::pathGrob(x=grconvertX(xy[,1],from='user',to='ndc'),
      y=grconvertY(xy[,2],from='user',to='ndc'),
      id=rep(seq_along(rings),vapply(rings,nrow,integer(1))),default.units='npc',rule='evenodd')
    grid::pushViewport(grid::viewport(clip=grid::as.path(path,rule='evenodd')))
    on.exit(grid::popViewport())
    offsets <- seq(-1,2,by=1/(density*par('din')[1]))
    xx <- as.vector(rbind(offsets,offsets+1)); yy <- rep(c(0,1),length(offsets))
    if(cross) {
      xx <- c(xx,as.vector(rbind(offsets,offsets-1)))
      yy <- rep(yy,2)
    }
    grid::grid.path(x=xx,y=yy,id=rep(seq_len(length(xx)/2),each=2),
      default.units='npc',gp=grid::gpar(col=color,fill=NA,lwd=lwd))
  }

  china_fill <- function(data,field,style) {
    china <- data$maps[data$maps$GID_0==style$china_layer$analysis_key,]
    if(field=='N1') {
      value <- china$N1
      color <- style$score_colors[match(value,style$score_values)]
      missing <- is.na(value)
    } else {
      value <- china[[field]]
      missing <- is.na(value) || value %in% c('Not estimable','Not included')
      color <- unname(style$class_colors[value])
    }
    list(color=if(missing)'white' else color,missing=missing,value=value)
  }

  draw_china_fill <- function(aux,data,field,style) {
    cf <- china_fill(data,field,style)
    plot(sf::st_geometry(aux),add=TRUE,col=cf$color,border=style$map_border,
         lwd=style$map_lwd)
    if(cf$missing) draw_polygon_hatch(sf::st_geometry(aux),style$na_hatch_color,
                                      style$na_hatch_density,lwd=style$hatch_lwd)
  }

  draw_map <- function(world,aux,data,field,rect,title,letter,style,cut,inset=FALSE) {
    panel_region(rect, c(0,0,1.55,0))
    match_id <- match(world$GID_0,data$maps$GID_0)
    if(field=='N1') {
      val <- data$maps$N1[match_id]
      fill <- style$score_colors[match(val,style$score_values)]; fill[is.na(val)] <- 'white'
    } else {
      val <- data$maps[[field]][match_id]; val[is.na(val)] <- 'Not included'
      fill <- unname(style$class_colors[val])
    }
    plot(sf::st_geometry(world),col=fill,border=style$map_border,lwd=style$map_lwd,
         xlim=style$map_xlim,ylim=style$map_ylim,axes=FALSE,reset=FALSE,asp=1,expandBB=c(0,0,0,0))
    missing <- if(field=='N1') is.na(val) else val %in% c('Not estimable','Not included')
    draw_polygon_hatch(sf::st_geometry(world)[missing],style$na_hatch_color,
                       style$na_hatch_density,lwd=style$hatch_lwd)
    draw_china_fill(aux,data,field,style)
    if(field=='N1') {
      improved <- data$maps$SDGIndex_improved[match_id]
      improved[is.na(improved)] <- FALSE
      draw_polygon_hatch(sf::st_geometry(world)[improved],style$index_hatch_color,
                         style$index_hatch_density,cross=TRUE,lwd=style$hatch_lwd_cross)
    }
    mtext(paste0(letter,'   ',title),side=3,adj=0,line=.15,cex=1.0,font=2,col='black')
    usr <- par('usr')
    deg_x <- function(v) grconvertX(v,'user','inches')*25.4
    deg_y <- function(v) grconvertY(v,'user','inches')*25.4
    key_deg <- c(-180, -65, -64, -4)
    inset_deg <- c(-180, -84, -78, 16)
    if(field=='N1') {
      lg <- c(deg_x(key_deg[1]),deg_x(key_deg[2]),deg_y(key_deg[3]),deg_y(key_deg[4]))
      panel_region(lg)
      plot.new(); plot.window(c(0,1),c(0,1))
      k <- length(style$score_values)
      for(row in 1L) {
        idx <- seq_len(k)
        left <- (seq_along(idx)-1)*.10
        bottom <- .52
        rect(left,bottom,left+.10,bottom+.14,col=style$score_colors[idx],
             border='#888888',lwd=style$hatch_lwd)
        text(left+.05,bottom-.085,style$score_values[idx],cex=.60,col='black')
      }
      rect(0,.24,.10,.34,col='white',border='#888888',lwd=style$hatch_lwd)
      rect(0,.24,.10,.34,col=style$na_hatch_color,density=style$na_hatch_density,angle=45,border=NA)
      text(.13,.29,'NA',adj=c(0,.5),cex=.60,col='black')
      rect(0,.02,.10,.14,col='white',border='#888888',lwd=style$hatch_lwd)
      for(angle in c(45,135)) rect(0,.02,.10,.14,col=style$index_hatch_color,
        density=style$index_hatch_density,angle=angle,border=NA)
      text(.13,.08,'Improved SDG Index\ntrajectories',adj=c(0,.5),cex=.60,col='black',xpd=NA)
    } else {
      inset_rect <- c(deg_x(inset_deg[1]), deg_x(inset_deg[2]),
                      deg_y(inset_deg[3]), deg_y(inset_deg[4]))
      legend_rect <- c(deg_x(-65),deg_x(180),deg_y(-59),deg_y(-37))
      draw_trajectory(data,field,inset_rect,'#444444',cut,'Global trajectory',TRUE,style,
                      label_top=identical(field,'tradeoff'))
      panel_region(legend_rect); plot.new()
      rect(.20,.59,.225,.79,col=style$class_colors['Improved'],border='#888888',lwd=style$hatch_lwd)
      text(.24,.69,'Improved trajectory',adj=c(0,.5),cex=.56)
      legend_right <- .24 + strwidth('Deteriorated trajectory / Non-significant',cex=.56)
      na_left <- legend_right - strwidth('NA',cex=.56)
      rect(na_left-.04,.59,na_left-.015,.79,col='white',border='#888888',lwd=style$hatch_lwd)
      rect(na_left-.04,.59,na_left-.015,.79,col=style$na_hatch_color,density=style$na_hatch_density,angle=style$na_hatch_angle,border=NA)
      text(legend_right,.69,'NA',adj=c(1,.5),cex=.56)
      rect(.20,.17,.225,.37,col=style$class_colors['Deteriorated'],border='#888888',lwd=style$hatch_lwd)
      text(.24,.27,'Deteriorated trajectory / Non-significant',adj=c(0,.5),cex=.56)

    }
  }

  assemble_fig1 <- function(data,world,aux,cfg,style) {
    FIG_MM$W <- style$width_mm
    FIG_MM$H <- style$height_mm
    FIG_MM$years <- seq.int(cfg$its$cutoff - cfg$its$h_before,
                            cfg$its$cutoff + cfg$its$h_after)
    par(family=style$family,oma=c(0,0,0,0),mar=c(0,0,0,0),ps=style$ps)
    plot.new()
    metrics <- c('SDGIndex',paste0('SDG',1:17))
    colors <- c('black',cfg$sdg_colors_18[1:17])
    g <- style$trajectory
    line_mm <- par('cin')[2]*25.4
    inset_l <- style$traj_pad[1] + style$traj_mar[2]*line_mm
    inset_r <- style$traj_pad[2] + style$traj_mar[4]*line_mm
    gx0 <- (style$width_mm - g$width + inset_r - inset_l)/2
    gx1 <- gx0 + g$width
    cw <- g$width/g$n_col
    ch <- (g$y1-g$y0)/g$n_row
    for(i in seq_along(metrics)) {
      col <- (i-1)%%g$n_col; row <- (i-1)%/%g$n_col
      x0 <- gx0+col*cw
      y1 <- g$y1-row*ch
      draw_trajectory(data,metrics[i],
                      c(x0+style$traj_pad[1],x0+cw-style$traj_pad[2],y1-ch+0.3,y1-0.7),
                      colors[i],cfg$its$cutoff,
                      if(i==1)'SDG Index' else paste('SDG',i-1),FALSE,style)
    }
    fx <- function(mm) mm/style$width_mm
    panel_region(c(0,style$width_mm,style$header_y-2.0,style$header_y+2.0)); plot.new()
    text(fx(style$margin),.5,'a',adj=0,font=2,cex=1.0)
    text(fx(style$margin+4.5),.5,'Trajectories of the SDG Index and 17 SDGs scores',adj=0,font=2,cex=1.0)
    fields <- c('N1','evenness','synergy','tradeoff')
    titles <- c('Number of SDGs with improved trajectories','Trajectories of evenness index','Trajectories of synergy network connectivity','Trajectories of trade-off network connectivity')
    for(i in 1:4) {
      m <- style$maps[[i]]
      draw_map(world,aux,data,fields[i],m,titles[i],letters[i+1],style,cfg$its$cutoff,i>1)
    }
  }
  figure_style$china_layer <- inputs$china_layer
  data <- prepare_fig1_itsa(analysis)
  top <- max(data$maps$N1,na.rm=TRUE)
  if(top!=max(figure_style$score_values)) {
   figure_style$score_values <- 0:top
   figure_style$score_colors <- c('#e3e3e3',grDevices::colorRampPalette(c('#d3e5f2','#04519a'))(top))
  }
  png <- file.path(out,'Fig1.png')
  page_w_in <- round(figure_style$width_mm/25.4*72)/72
  page_h_in <- round(figure_style$height_mm/25.4*72)/72
  world <- inputs$maps$world
  aux <- inputs$maps$auxiliary
  grDevices::png(png,width=page_w_in,height=page_h_in,units='in',res=figure_style$dpi,
                 type='cairo',bg='white',pointsize=figure_style$ps)
  assemble_fig1(data,world,aux,cfg,figure_style); invisible(dev.off())
}
