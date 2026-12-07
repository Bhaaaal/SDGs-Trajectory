figure_style <- list(
  width_mm = 170, height_mm = 199, dpi = 600, family = 'Arial', ps = 7,
  score_values = 0:6,
  score_colors = c('#e3e3e3', grDevices::colorRampPalette(c('#d3e5f2','#04519a'))(6)),
  index_hatch_color = '#ddb0b9', index_hatch_density = 36,
  class_colors = c(Improved = '#2e75ad', Deteriorated = '#dedede',
                  `No significant change` = '#dedede', Mixed = '#dedede',
                  `Not estimable` = '#ffffff', `Not included` = '#ffffff'),
  na_hatch_color = '#999999', na_hatch_density = 36, na_hatch_angle = 45,
  map_xlim = c(-180, 180), map_ylim = c(-90, 85),
  map_border = '#777777', map_lwd = 0.34,
  hatch_lwd = 0.34, hatch_lwd_cross = 0.34,
  trajectory = list(n_col = 6, n_row = 3, width = 166.5, y0 = 100, y1 = 194),
  traj_mar = c(1.15, 1.25, 0.95, 0.25),
  traj_pad = c(0.15, 0.35),
  maps = list(c(1.5, 84.0, 55.5, 99.5), c(86.0, 168.5, 55.5, 99.5),
              c(1.5, 84.0, 7.0, 51.0), c(86.0, 168.5, 7.0, 51.0)),
  legend = list(x0 = 1.5, x1 = 168.5, y0 = 1.0, y1 = 5.2),
  margin = 1.5, header_y = 196.5, footer_y = 2.2
)


