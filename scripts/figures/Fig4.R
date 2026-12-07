# Plot proportions as violins.
plot_proportion <- function(final_data) {
  stages <- c("Stage2", "Stage3", "Stage1", "Stage7")
  plot_data <- final_data %>%
    select(all_of(stages)) %>%
    pivot_longer(cols = all_of(stages), names_to = "Stage", values_to = "Proportion") %>%
    filter(!is.na(Proportion)) %>%
    mutate(Stage = factor(Stage, levels = stages))

  kw_result <- kruskal.test(Proportion ~ Stage, data = plot_data)
  overall_p <- kw_result$p.value
  overall_sig <- case_when(overall_p < 0.001 ~ "***", overall_p < 0.01 ~ "**", overall_p < 0.05 ~ "*", TRUE ~ "ns")

  pairwise_results <- rstatix::dunn_test(
    plot_data, Proportion ~ Stage, p.adjust.method = "BH")
  adjusted_p <- setNames(pairwise_results$p.adj,
                        paste(pairwise_results$group1, pairwise_results$group2, sep = "-"))
  sig_letters <- if (overall_p < 0.05) {
    multcompView::multcompLetters2(
      Proportion ~ Stage, adjusted_p, as.data.frame(plot_data),
      compare = "<", threshold = 0.05)$Letters
  } else setNames(rep("", length(stages)), stages)
  sig_data <- data.frame(Stage = names(sig_letters), label = unname(sig_letters), y = 1.17)
  sig_data$Stage <- factor(sig_data$Stage, levels = stages)

  fill_colors <- cfg$fill_colors
  line_colors <- cfg$line_colors

  p <- ggplot(plot_data, aes(x = Stage, y = Proportion, fill = Stage, color = Stage)) +
    geom_violin(trim = TRUE, scale = "width", width = 0.70, linewidth = 0.7) +
    stat_summary(fun = mean, geom = "point", shape = 22, size = 2.8, fill = "white", stroke = 0.5) +
    geom_text(data = sig_data, aes(x = Stage, y = y, label = label), inherit.aes = FALSE,
              color = "black", size = 5.5) +
    annotate("text", x = 0.57, y = 1.25, label = overall_sig, hjust = 0, size = 7, fontface = "bold") +
    scale_fill_manual(values = fill_colors) +
    scale_color_manual(values = line_colors) +
    scale_x_discrete(limits = stages,
                     labels = c(Stage2 = "Prioritized\nadvancement", Stage3 = "Systemic\ntransformation",
                                Stage1 = "Targeted\ncatch-up", Stage7 = "Protective\nmaintenance")) +
    scale_y_continuous(breaks = c(0, 0.5, 1.0), labels = c("0.0", "0.5", "1.0"), expand = expansion(mult = 0)) +
    coord_cartesian(ylim = c(-0.11, 1.285)) +
    labs(x = NULL, y = "Proportion") +
    theme_classic(base_size = 15) +
    theme(legend.position = "none",
          axis.title.y = element_text(size = 18, color = "black", margin = margin(r = 15)),
          axis.text.x = element_text(size = 14, color = "black", lineheight = 1.05, margin = margin(t = 8)),
          axis.text.y = element_text(size = 15, color = "black"),
          axis.ticks = element_line(color = "black", linewidth = 0.7),
          axis.line = element_blank(),
          panel.border = element_rect(color = "black", fill = NA, linewidth = 0.9),
          plot.margin = margin(15, 15, 15, 15))
  list(plot = p, kw = kw_result, dunn = pairwise_results, sig_data = sig_data)
}

# Plot trend category proportions.
plot_stage_counts <- function(stage_counts_df) {
  df <- stage_counts_df %>% filter(SDG != "SDGtotal")
  df_long <- df %>%
    pivot_longer(cols = -SDG, names_to = "Stage", values_to = "Count") %>%
    group_by(SDG) %>%
    mutate(Percentage = Count / sum(Count) * 100) %>%
    ungroup()

  df_long$SDG <- factor(df_long$SDG, levels = paste0("SDG", 17:1))
  stage_levels <- c("can't be evaluated", as.character(1:27))
  df_long$Stage <- factor(df_long$Stage, levels = stage_levels)

  red_colors <- cfg$red_colors; blue_colors <- cfg$blue_colors; green_colors <- cfg$green_colors
  stage_colors <- c("can't be evaluated" = "#FFFFFF",
                    setNames(c(red_colors, blue_colors, green_colors), as.character(1:27)))

  p <- ggplot(df_long, aes(x = SDG, y = Percentage, fill = Stage)) +
    geom_col(width = 0.82, color = "#303030", linewidth = 0.25, position = position_stack(reverse = TRUE)) +
    coord_flip() +
    scale_fill_manual(values = stage_colors, drop = FALSE) +
    scale_y_continuous(breaks = seq(0, 100, 20), limits = c(0, 100), expand = c(0, 0)) +
    labs(x = NULL, y = NULL) +
    theme_classic(base_size = 12) +
    theme(legend.position = "none",
          axis.text.y = element_text(size = 11, color = "black"),
          axis.text.x = element_text(size = 10, color = "black"),
          axis.ticks.y = element_blank(),
          panel.grid = element_blank(),
          plot.margin = margin(10, 15, 10, 10))
  p
}

# Draw and save Figure 4.
render_fig4 <- function(analysis) {
  out <- cfg$analysis$out_dir
  dir.create(out,recursive=TRUE,showWarnings=FALSE)
  sdg <- analysis$raw[analysis$raw$Country != 'World',]
  goals <- cfg$sdg_goals
  trends <- assign_trend_stage(fit_trends(sdg,
    analysis$expectation$positive,analysis$expectation$negative,goals))
  counts <- table(factor(trends$SDG,levels=paste0('SDG',1:17)),
    factor(ifelse(is.na(trends$stage),"can't be evaluated",as.character(trends$stage)),
           levels=c("can't be evaluated",as.character(1:27))))
  counts_df <- rownames_to_column(as.data.frame.matrix(counts),'SDG')
  props <- analysis$expectation$proportions
  v <- plot_proportion(props)
  pa <- suppressMessages(plot_stage_counts(counts_df) +
    scale_x_discrete(labels=function(x) sub('SDG','SDG ',x)) +
    scale_y_continuous(breaks=seq(0,100,20),minor_breaks=seq(0,100,4),
      guide=guide_axis(minor.ticks=TRUE),limits=c(0,100),expand=c(0,0),oob=scales::squish) +
    theme(text=element_text(family='Arial'),axis.text.y=element_text(size=6),
      axis.text.x=element_text(size=6),plot.margin=margin(2,5,2,2)))
  pb <- suppressMessages(v$plot + theme(text=element_text(family='Arial'),
    axis.title.y=element_text(size=7,margin=margin(r=5)),
    axis.text.x=element_text(size=5,margin=margin(t=4)),axis.text.y=element_text(size=6),
    axis.ticks=element_line(linewidth=.25),panel.border=element_rect(linewidth=.3),
    plot.margin=margin(2,2,2,2)) +
    scale_x_discrete(limits=c('Stage2','Stage3','Stage1','Stage7'),
                     labels=c('Prioritized\nadvancement','Systemic\ntransformation',
                              'Targeted\ncatch-up','Protective\nmaintenance')))
  nsr_theme <- theme(
    text=element_text(family='Arial',colour='black'),
    plot.background=element_rect(fill=NA,colour=NA),
    panel.background=element_rect(fill='white',colour=NA),
    panel.border=element_rect(colour='black',linewidth=.3,fill=NA),
    axis.line=element_line(colour='black',linewidth=.3),
    axis.ticks=element_line(colour='black',linewidth=.3),
    legend.background=element_rect(fill=NA,colour=NA),
    legend.key=element_rect(fill=NA,colour=NA))
  pa <- pa + nsr_theme + theme(panel.border=element_blank(),
    axis.ticks.y=element_line(colour='black',linewidth=.3),
    axis.ticks.length.x=grid::unit(4,'pt'),axis.ticks.length.y=grid::unit(2,'pt'),
    axis.minor.ticks.x.bottom=element_line(colour='black',linewidth=.3),
    axis.minor.ticks.length.x.bottom=grid::unit(2,'pt'))
  pb <- pb + nsr_theme + theme(axis.line=element_blank())
  pb$layers[[1]]$aes_params$linewidth <- .3
  pb$layers[[2]]$aes_params$size <- 1
  pb$layers[[2]]$aes_params$stroke <- .25
  pb$layers[[3]]$aes_params$size <- 2
  pb$layers <- pb$layers[-4]
  kw_mark <- if(v$kw$p.value < .01) '***' else if(v$kw$p.value < .05) '**' else 'ns'
  pb <- pb + annotate('text',x=.57,y=1.25,label=kw_mark,
    hjust=0,vjust=1,size=7/ggplot2::.pt,fontface='bold',family='Arial')
  PAGE_PT <- round(140/25.4*72)
  PAGE_IN <- PAGE_PT/72
  draw_panel_c <- local({
  W <- 212/72*25.4
  H <- 188/72*25.4

  ramp_red   <- c('#DEC3C7','#D2AFB6','#C79AA3','#BC8792','#B1747E','#A8606E','#9D4B5B','#913948','#852438')
  ramp_blue  <- c('#C0DCEA','#ABD0E2','#92C5DC','#7DB9D5','#68AECD','#53A3C6','#3B97BE','#288DB8','#1380B1')
  ramp_green <- c('#DFECD5','#D0E7C9','#C6E0BB','#BADAAD','#AFD4A0','#A2CF93','#97C886','#8FC379','#83BB6B')
  row_ramps  <- list(ramp_red,ramp_blue,ramp_green)
  row_cols   <- c('#862538','#137fb2','#83bc6b')
  row_arrows <- c('\u2191','\u2192','\u2193')
  col_arrows <- c('\u2191','\u2192','\u2193')
  p_arrows   <- c('\u2193','\u2192','\u2191')
  GREY <- '#808080'

  arrow_ramp <- c('#DBEBD8','#D8E9DA','#D5E7DC','#D2E5DE','#CFE4E0','#CBE2E2',
                  '#C8E0E4','#C5DFE6','#C2DDE8','#C0DBE9','#C2D9E6','#C5D7E3','#C8D5E0',
                  '#CAD2DD','#CDD0DA','#D0CED7','#D2CCD5','#D5CAD2','#D7C8CF','#DAC6CC')
  arrow_head <- '#DAC6CC'
  gx0 <- 16.5; gx1 <- (round(140/25.4*72)-13-180)/72*25.4
  cw  <- (gx1-gx0)/9
  rowy <- list(c(44.0,54.0), c(31.5,41.5), c(19.0,29.0))
  hdr <- c(55.5,60.0)

  ax_t   <- 2.50
  ax_gap <- 1.90

  OV <- 0.10
  grad <- function(x0,x1,y0,y1,from,to,n=64,horizontal=FALSE) {
    cols <- grDevices::colorRampPalette(c(from,to))(n)
    if(horizontal) {
      xs <- seq(x0,x1,length.out=n+1)
      for(i in seq_len(n)) rect(xs[i],y0,xs[i+1]+OV,y1,col=cols[i],border=NA)
    } else {
      ys <- seq(y0,y1,length.out=n+1)
      for(i in seq_len(n)) rect(x0,ys[i],x1,ys[i+1]+OV,col=cols[i],border=NA)
    }
  }

  grad_vertical <- function(x0,x1,y0,y1,cols) {
    n <- length(cols)
    ys <- seq(y0,y1,length.out=n+1)
    for(i in seq_len(n)) rect(x0,ys[i],x1,ys[i+1]+OV,col=cols[i],border=NA)
  }

  draw_panel_c <- function(bg='white', fig=c(0,1,0,1)) {
    par(fig=fig, family='Arial',mar=c(0,0,0,0),ps=7,xaxs='i',yaxs='i',bg=bg)
    plot.new(); plot.window(c(0,W),c(0,H))

    for(r in 1:3) {
      yy <- rowy[[r]]
      for(c in 1:9) {
        x0 <- gx0+(c-1)*cw
        rect(x0,yy[1],x0+cw,yy[2],col=row_ramps[[r]][c],border='white',lwd=.34)
      }
    }
    rect(gx0,rowy[[3]][1],gx1,hdr[2],border='black',lwd=.34)
    for(g in 1:2) segments(gx0+g*3*cw,rowy[[3]][1],gx0+g*3*cw,hdr[2],col='black',lwd=.34)

    for(c in 0:9) {
      x <- gx0+c*cw
      segments(x,rowy[[1]][2],x,hdr[2],col='#b3b3b3',lwd=.36)
    }
    for(c in 1:9) {
      a <- col_arrows[(c-1)%%3+1]
      xc <- gx0+(c-0.5)*cw
      text(xc-1.0,mean(hdr),'N',cex=.78,font=2,col=GREY)
      text(xc+1.2,mean(hdr),a,cex=.78,font=2,col=GREY)
    }

    ax0 <- gx0 - ax_gap - ax_t; ax1 <- gx0 - ax_gap
    ax_top <- hdr[2]
    ax_bot <- rowy[[3]][1] - ax_gap - ax_t
    n_slice <- 104
    ax_cols <- grDevices::colorRampPalette(arrow_ramp)(n_slice)
    grad_vertical(ax0,ax1,ax_bot,ax_top,ax_cols)
    polygon(c(ax0-1.08,mean(c(ax0,ax1)),ax1+1.08),
            c(ax_top,ax_top+2.6,ax_top),col=arrow_head,border=NA)
    text(mean(c(ax0,ax1)),ax_top+4.4,'Score',cex=1.0,font=2,col='black')

    for(r in 1:3) {
      yy <- rowy[[r]]
      text(1.0,mean(yy),sprintf('Score %s',row_arrows[r]),adj=c(0,.5),
           cex=.95,font=2,col=row_cols[r])
    }

    ay0 <- ax_bot; ay1 <- ay0 + ax_t
    grad(ax0,gx1-2.6,ay0,ay1,'#f2f2f2','#b3b3b3',n=120,horizontal=TRUE)
    polygon(c(gx1-2.6,gx1-2.6,gx1),c(ay0,ay1,mean(c(ay0,ay1))),col='#b3b3b3',border=NA)
    text(gx1+0.8,mean(c(ay0,ay1)),'P',adj=c(0,.5),cex=1.0,font=2,col='black')

    for(g in 1:3) {
      xc <- gx0+(g-0.5)*3*cw
      text(xc,12.6,paste('P',p_arrows[g]),cex=.95,font=2,col=GREY)
      text(xc-1.6,12.6,'',cex=.95)
    }

    lx0 <- 8.5; lx1 <- gx1; ly0 <- 1.0; ly1 <- 10.6
    rect(lx0,ly0,lx1,ly1,border='black',lwd=.34)
    left_txt  <- c('Score: SDGs score','P: Positive connectivity','N: Negative connectivity')
    right_txt <- c(sprintf('%s : Significantly increasing','\u2191'),
                   sprintf('%s: Non-significant','\u2192'),
                   sprintf('%s : Significantly decreasing','\u2193'))
    ys <- seq(ly1-2.2,ly0+2.2,length.out=3)
    for(i in 1:3) {
      text(lx0+1.6,ys[i],left_txt[i], adj=c(0,.5),cex=.72,col='black')
      text(lx0+34.0,ys[i],right_txt[i],adj=c(0,.5),cex=.72,col='black')
    }
    invisible(NULL)
  }


  draw_panel_c
  })
  C_RECT <- c(180,200,392,388)
  to_vp <- function(x0,y0,x1,y1) list(x=(x0+x1)/2/PAGE_PT, y=1-(y0+y1)/2/PAGE_PT,
                                      width=(x1-x0)/PAGE_PT, height=(y1-y0)/PAGE_PT)
  vp_a <- to_vp(8,8,PAGE_PT-8,197)
  vp_b <- to_vp(8,216,176,PAGE_PT-9)
  draw <- function() {
    draw_panel_c(fig=c(C_RECT[1]/PAGE_PT,C_RECT[3]/PAGE_PT,
                       1-C_RECT[4]/PAGE_PT,1-C_RECT[2]/PAGE_PT))
    print(pa, vp=do.call(grid::viewport, vp_a))
    print(pb, vp=do.call(grid::viewport, vp_b))
    lab <- function(t,x,y) grid::grid.text(t,x=x,y=y,just=c('left','top'),
      gp=grid::gpar(fontfamily='Arial',fontsize=7,fontface='bold'))
    lab('a', 0.02, 1-4/PAGE_PT)
    lab('b', 0.02, 1-204/PAGE_PT)
  }
  grDevices::png(file.path(out,'Fig4.png'),width=PAGE_IN,height=PAGE_IN,units='in',res=600,type='cairo',bg='white')
  draw(); invisible(dev.off())
}
