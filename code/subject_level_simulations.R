######################################
## Individual Sims Plots

# Colors
pd$colors <- 0 #'#00BFC4'
pd$colors[pd$hidden == 1] <- 1  #'#F8766D'
pd$colors[pd$sim == 1] <- 2  #'black'
pd$colors <- factor(pd$colors)

# linesize, textsize, legend text size, legend location
ls = 1.5
ts = 15
lts = 5
if (addLegend == T) {
  lloc <- c(0, 1)
} else {
  lloc <- 'none'
}

# Plot choices and RTs 

## choices hidden

p.choicesH <- 
  
  ggplot(data = pd) +
  geom_hline(yintercept = .5, alpha = .25) +
  geom_vline(xintercept = 0, alpha = .25) +
  
  geom_line(
    data = pd[pd$hidden == 1 & pd$sim == 0, ],
    aes(x = bin, y = pre_y),
    color = '#F8766D',
    linetype = 'solid',
    size = ls
  ) +
  geom_errorbar(
    data = pd[pd$hidden == 1 & pd$sim == 0, ],
    aes(
      x = bin,
      ymin = pre_y - pre_y_sd,
      ymax = pre_y + pre_y_sd
    ),
    color = '#F8766D',
    size = ls,
    width = .2
  ) +
  
  geom_line(
    data = pd[pd$hidden == 1 & pd$sim == 1, ],
    aes(x = bin, y = pre_y),
    color = 'black',
    linetype = 'dashed',
    size = ls
  ) +
  geom_ribbon(
    data = pd[pd$hidden == 1 & pd$sim == 1, ],
    aes(
      x = bin,
      ymin = pre_y - pre_y_sd,
      ymax = pre_y + pre_y_sd
    ),
    color = NA,
    fill = "grey30",
    alpha = .25
  ) +
  
  scale_x_continuous(breaks = seq(-4, 4, 1)) +
  coord_cartesian(ylim = c(0, 1)) +
  theme_classic() +
  theme(
    panel.border = element_rect(
      colour = "black",
      fill = NA,
      size = 1
    ),
    plot.title = element_text(
      hjust = 0.5,
      size = ts + 2,
      face = 'bold'
    ),
    axis.text = element_text(size = ts - 2),
    axis.title = element_text(size = ts),
    legend.position = 'none'
  ) +
  labs(title = paste0("Subject ", indiv.title),
       x = "Value Difference (L-R)",
       y = "P(Choose Left)")

## choices visible

p.choicesV <- 
  
  ggplot(data = pd) +
  geom_hline(yintercept = .5, alpha = .25) +
  geom_vline(xintercept = 0, alpha = .25) +
  
  geom_line(
    data = pd[pd$hidden == 0 & pd$sim == 0, ],
    aes(x = bin, y = pre_y),
    color = '#00BFC4',
    linetype = 'solid',
    size = ls
  ) +
  geom_errorbar(
    data = pd[pd$hidden == 0 & pd$sim == 0, ],
    aes(
      x = bin,
      ymin = pre_y - pre_y_sd,
      ymax = pre_y + pre_y_sd
    ),
    color = '#00BFC4',
    size = ls,
    width = .2
  ) +
  
  geom_line(
    data = pd[pd$hidden == 0 & pd$sim == 1, ],
    aes(x = bin, y = pre_y),
    color = "black",
    linetype = 'dashed',
    size = ls
  ) +
  geom_ribbon(
    data = pd[pd$hidden == 0 & pd$sim == 1, ],
    aes(
      x = bin,
      ymin = pre_y - pre_y_sd,
      ymax = pre_y + pre_y_sd
    ),
    color = NA,
    fill = "grey30",
    alpha = .25
  ) +
  
  scale_x_continuous(breaks = seq(-4, 4, 1)) +
  coord_cartesian(ylim = c(0, 1)) +
  theme_classic() +
  theme(
    panel.border = element_rect(
      colour = "black",
      fill = NA,
      size = 1
    ),
    plot.title = element_text(
      hjust = 0.5,
      size = ts + 2,
      face = 'bold'
    ),
    axis.text = element_text(size = ts - 2),
    axis.title = element_text(size = ts),
    legend.position = 'none'
  ) +
  labs(title = '',
       x = "Value Difference (L-R)",
       y = "P(Choose Left)")

## RTs hidden

p.rtH <- 
  ggplot(data = pd) +
  geom_vline(xintercept = 0, alpha = .25) +
  
  geom_line(
    data = pd[pd$hidden == 1 & pd$sim == 0, ],
    aes(x = bin, y = pre_rt),
    color = '#F8766D',
    linetype = 'solid',
    size = ls
  ) +
  geom_errorbar(
    data = pd[pd$hidden == 1 & pd$sim == 0, ],
    aes(
      x = bin,
      ymin = pre_rt - pre_rt_sd,
      ymax = pre_rt + pre_rt_sd
    ),
    color = "#F8766D",
    size = ls,
    width = .2
  ) +
  
  geom_line(
    data = pd[pd$hidden == 1 & pd$sim == 1, ],
    aes(x = bin, y = pre_rt),
    color = "black",
    linetype = 'dashed',
    size = ls
  ) +
  
  geom_ribbon(
    data = pd[pd$hidden == 1 & pd$sim == 1, ],
    aes(
      x = bin,
      ymin = pre_rt - pre_rt_sd,
      ymax = pre_rt + pre_rt_sd
    ),
    color = NA,
    fill = "grey30",
    alpha = .25
  ) +
  
  scale_x_continuous(breaks = seq(-4, 4, 1)) +
  coord_cartesian(
    ylim = c(0, round_any(max(pd$pre_rt + pd$pre_rt_sd, na.rm = T), 1000, f = ceiling))
  ) +
  theme_classic() +
  theme(
    panel.border = element_rect(
      colour = "black",
      fill = NA,
      size = 1
    ),
    plot.title = element_text(
      hjust = 0.5,
      size = ts + 2,
      face = 'bold'
    ),
    axis.text = element_text(size = ts - 2),
    axis.title = element_text(size = ts),
    legend.position = 'none'
  ) +
  labs(title = '',
       x = "Value Difference (L-R)",
       y = "Response Time (ms)")

## RTs visible

p.rtV <- 
  
  ggplot(data = pd) +
  geom_vline(xintercept = 0, alpha = .25) +
  geom_line(
    data = pd[pd$hidden == 1 & pd$sim == 0, ],
    aes(x = bin, y = pre_rt, color = colors),
    linetype = 'solid',
    alpha = 0
  ) +
  
  geom_line(
    data = pd[pd$hidden == 0 & pd$sim == 0, ],
    aes(x = bin, y = pre_rt, color = colors),
    linetype = 'solid',
    size = ls
  ) +
  geom_errorbar(
    data = pd[pd$hidden == 0 & pd$sim == 0, ],
    aes(
      x = bin,
      ymin = pre_rt - pre_rt_sd,
      ymax = pre_rt + pre_rt_sd
    ),
    color = '#00BFC4',
    size = ls,
    width = .2
  ) +
  
  geom_line(
    data = pd[pd$hidden == 0 & pd$sim == 1, ],
    aes(x = bin, y = pre_rt, color = colors),
    linetype = 'dashed',
    size = ls
  ) +
  geom_ribbon(
    data = pd[pd$hidden == 0 & pd$sim == 1, ],
    aes(
      x = bin,
      ymin = pre_rt - pre_rt_sd,
      ymax = pre_rt + pre_rt_sd
    ),
    color = NA,
    fill = "grey30",
    alpha = .25
  ) + 
  
  scale_color_manual(
    labels = c('Visible', 'Hidden', 'Simulated'),
    values = c('#00BFC4', '#F8766D', 'black')
  ) +
  scale_x_continuous(breaks = seq(-4, 4, 1)) +
  coord_cartesian(ylim = c(0, round_any(
    max(pd$pre_rt + pd$pre_rt_sd, na.rm = T), 1000, f = ceiling
  ))) +
  theme_classic() +
  theme(
    panel.border = element_rect(
      colour = "black",
      fill = NA,
      size = 1
    ),
    plot.title = element_text(
      hjust = 0.5,
      size = ts + 2,
      face = 'bold'
    ),
    axis.text = element_text(size = ts - 2),
    axis.title = element_text(size = ts)
  ) +
  theme(
    legend.position = lloc,
    legend.justification = c(0, 1),
    legend.title = element_blank(),
    legend.background = element_rect(fill = "transparent")
  ) +
  labs(title = '',
       x = "Value Difference (L-R)",
       y = "Response Time (ms)")

## Last fix hidden

p.lastFixH <- 
  
  ggplot(data = pd2) +
  geom_hline(yintercept = .5, alpha = .25) +
  geom_vline(xintercept = 0, alpha = .25) +
  
  geom_line(
    data = pd2[pd2$hidden == 1 & pd2$sim == 0, ],
    aes(x = bin, y = pre_y),
    color = '#F8766D',
    linetype = 'solid',
    size = ls
  ) +
  geom_errorbar(
    data = pd2[pd2$hidden == 1 & pd2$sim == 0, ],
    aes(
      x = bin,
      ymin = pre_y - pre_y_sd,
      ymax = pre_y + pre_y_sd
    ),
    color = '#F8766D',
    size = ls,
    width = .2
  ) +
  
  geom_line(
    data = pd2[pd2$hidden == 1 & pd2$sim == 1, ],
    aes(x = bin, y = pre_y),
    color = 'black',
    linetype = 'dashed',
    size = ls
  ) +
  geom_ribbon(
    data = pd2[pd2$hidden == 1 & pd2$sim == 1, ],
    aes(
      x = bin,
      ymin = pre_y - pre_y_sd,
      ymax = pre_y + pre_y_sd
    ),
    color = NA,
    fill = "grey30",
    alpha = .25
  ) +
  
  scale_x_continuous(breaks = seq(-4, 4, 1)) +
  coord_cartesian(ylim = c(0, 1)) +
  theme_classic() +
  theme(
    panel.border = element_rect(
      colour = "black",
      fill = NA,
      size = 1
    ),
    plot.title = element_text(
      hjust = 0.5,
      size = ts + 2,
      face = 'bold'
    ),
    axis.text = element_text(size = ts - 2),
    axis.title = element_text(size = ts),
    legend.position = 'none'
  ) +
  labs(title = "",
       x = "Last seen - other item rating",
       y = "P(last fixation to chosen)")

## last fix visible

p.lastFixV <- 
  
  ggplot(data = pd2) +
  geom_hline(yintercept = .5, alpha = .25) +
  geom_vline(xintercept = 0, alpha = .25) +
  
  geom_line(
    data = pd2[pd2$hidden == 0 & pd2$sim == 0, ],
    aes(x = bin, y = pre_y),
    color = '#00BFC4',
    linetype = 'solid',
    size = ls
  ) +
  geom_errorbar(
    data = pd2[pd2$hidden == 0 & pd2$sim == 0, ],
    aes(
      x = bin,
      ymin = pre_y - pre_y_sd,
      ymax = pre_y + pre_y_sd
    ),
    color = '#00BFC4',
    size = ls,
    width = .2
  ) +
  
  geom_line(
    data = pd2[pd2$hidden == 0 & pd2$sim == 1, ],
    aes(x = bin, y = pre_y),
    color = 'black',
    linetype = 'dashed',
    size = ls
  ) +
  geom_ribbon(
    data = pd2[pd2$hidden == 0 & pd2$sim == 1, ],
    aes(
      x = bin,
      ymin = pre_y - pre_y_sd,
      ymax = pre_y + pre_y_sd
    ),
    color = NA,
    fill = "grey30",
    alpha = .25
  ) +
  
  scale_x_continuous(breaks = seq(-4, 4, 1)) +
  coord_cartesian(ylim = c(0, 1)) +
  theme_classic() +
  theme(
    panel.border = element_rect(
      colour = "black",
      fill = NA,
      size = 1
    ),
    plot.title = element_text(
      hjust = 0.5,
      size = ts + 2,
      face = 'bold'
    ),
    axis.text = element_text(size = ts - 2),
    axis.title = element_text(size = ts),
    legend.position = 'none'
  ) +
  labs(title = "",
       x = "Last seen - other item rating",
       y = "P(last fixation to chosen)")




indiv.figures[[ind]] <-
  grid.arrange(
    arrangeGrob(
      p.choicesH,
      p.rtH,
      p.lastFixH,
      p.choicesV,
      p.rtV,
      p.lastFixV,
      nrow = 2,
      vp = viewport(width = 0.9, height = 0.9)
    )
  )
