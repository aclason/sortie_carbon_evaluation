library(ggplot2)
library(data.table)
library(dplyr)
library(lme4)
library(lmerTest)
library(emmeans)
source(file.path("R","00-utils","utils.R"))


in_path <- "04_out_carbon"
out_path <- "05_out_analysis"

# Import data ------------------------------------------------------------------------------
# SBS ------
MSL_trees_sl <- readRDS(file.path(in_path,"MSL_trees_sl.RDS"))
FSL_trees_sl <- readRDS(file.path(in_path,"FSL_trees_sl.RDS"))

# ICH -------
MSL_trees_dc <- readRDS(file.path(in_path,"MSL_trees_dc.RDS"))
FSL_trees_dc <- readRDS(file.path(in_path,"FSL_trees_dc.RDS"))


# Table 1 convergence - linear models of difference between treatments over time ----------
# SBS ------
MSL_trees_sl[,`:=`(Unit = as.factor(Unit),
                   TSH = Year - 1992)]

#model1 <- lmer(MgHa ~ Treatment * TSH + (TSH | Unit), 
 #              data = MSL_trees_sl) #doesn't converge with random slope
model1 <- lmer(MgHa ~ Treatment * TSH + (1 | Unit), 
               data = MSL_trees_sl)

#model1 <- lmer(MgHa ~ Treatment * TSH + (1 + TSH | Unit), 
 #              data = MSL_trees_sl) #doesn't converge with random slope
anova(model1)
#when do they converge - Post-hoc comparisons at each year
years_to_test <- unique(MSL_trees_sl$TSH)
results <- data.frame(Year = numeric(), 
                      heavy_no = numeric(),
                      heavy_med = numeric(),
                      light_med = numeric())

for (yr in years_to_test) {
  emmeans_res <- emmeans(model1, pairwise ~ Treatment | TSH, at = list(TSH = yr))
  hn <- summary(emmeans_res$contrasts)$p.value[1]  #heavy vs light/no
  hm <- summary(emmeans_res$contrasts)$p.value[2]  #heavy vs med
  lmd <- summary(emmeans_res$contrasts)$p.value[3]  #light/no vs.med
  results <- rbind(results, data.frame(Year = yr, heavy_no = hn,
                                       heavy_med = hm,
                                       light_med = lmd))
}
results_dt <- data.table(results)
setkey(results_dt, Year)

# Find the first year where p > 0.05
heavy_light_same <- results_dt[heavy_no > 0.05, min(Year)] 
heavy_med_same <- results_dt[heavy_med > 0.05, min(Year)] 
light_med_same <- results_dt[light_med > 0.05, min(Year)] 


# ICH -----
MSL_trees_dc[,`:=`(Unit = as.factor(Unit),
                   TSH = Year - 1992)]
model1 <- lmer(MgHa ~ Treatment * TSH + (1 | Unit), 
               data = MSL_trees_dc)

anova(model1)


#when do they converge - Post-hoc comparisons at each year
years_to_test <- sort(unique(MSL_trees_dc$TSH))
results <- data.frame(Year = numeric(),
                      cc_hr = numeric(),
                      cc_lr = numeric(),
                      cc_nh = numeric(),
                      hr_lr = numeric(),
                      hr_nh = numeric(),
                      lr_nh = numeric())

for (yr in years_to_test) {
  emmeans_res <- emmeans(model1, pairwise ~ Treatment | TSH, at = list(TSH = yr))
  ch <- summary(emmeans_res$contrasts)$p.value[1]  #cc v hr
  cl <- summary(emmeans_res$contrasts)$p.value[2]  #
  cn <- summary(emmeans_res$contrasts)$p.value[3]  #
  hl <- summary(emmeans_res$contrasts)$p.value[4]  #
  hn <- summary(emmeans_res$contrasts)$p.value[5]  #
  ln <- summary(emmeans_res$contrasts)$p.value[6]  #
  results <- rbind(results, data.frame(Year = yr, cc_hr = ch,
                                       cc_lr = cl,
                                       cc_nh = cn,
                                       hr_lr = hl,
                                       hr_nh = hn,
                                       lr_nh = ln))
}
results_dt <- data.table(results)
setkey(results_dt, Year)
# Find the first year where p > 0.05
# Find the first year where p > 0.05
cc_hr <- results_dt[cc_hr > 0.05, min(Year)] 
cc_lr <- results_dt[cc_lr > 0.05, min(Year)] 
cc_nh <- results_dt[cc_nh > 0.05, min(Year)] 
hr_lr <- results_dt[hr_lr > 0.05, min(Year)] 
hr_nh <- results_dt[hr_nh > 0.05, min(Year)] 
lr_nh <- results_dt[lr_nh > 0.05, min(Year)] 


columns_to_check <- setdiff(colnames(results_dt), "Year")
lapply(columns_to_check, function(col) {
  results_dt[get(col) > 0.05, min(Year, na.rm = TRUE)]
})

# Figures for convergence analysis

# Figure 6A ----
ggplot(NULL,
       aes(x = Year, y = MgHa, fill = Treatment, group = Treatment)) +
  geom_smooth(data = MSL_trees_sl_sum_ty, aes(col = Treatment), size = 1.2, method = "lm") +
  #scale_x_continuous(breaks = seq(0, 28, by = 2), expand = expansion(mult = c(0, 0.05))) +
  scale_colour_manual(
    values = c("#6C4191", "#66BBBB", "#DD4444"),
    breaks = c("light/no", "med", "heavy"),
    labels = c("High retention", "Medium retention", "Low retention")
  ) +
  scale_fill_manual(
    values = c("#6C4191", "#66BBBB", "#DD4444"),
    breaks = c("light/no", "med", "heavy"),
    labels = c("High retention", "Medium retention", "Low retention")
  ) +
  coord_cartesian(ylim = c(0, 160), xlim = c(1990,2087)) +
  labs(
    x = "Year",
    y = "Live carbon (Mg/ha)",
    col = "Treatment",
    fill = "Treatment",
    shape = "Treatment"
  ) +
  geom_ribbon(
    data = MSL_trees_sl_sum_ty,
    aes(ymin = MgHa - ci, ymax = MgHa + ci),
    alpha = 0.1,
    linetype = "solid",
    color = "grey"
  ) +
  geom_point(
    data = FSL_trees_sl,
    aes(shape = Treatment),
    size = 1 ,
    position = position_dodge(width = 3)
  )+
  scale_shape_manual(
    values = c(24, 23, 21),
    breaks = c("light/no", "med", "heavy"),
    labels = c("High retention", "Medium retention", "Low retention")
  )+
  annotate("segment", x = 1985, xend = 2092, y = LineValue_SL, 
           yend = LineValue_SL, color = "gray", lty = 2, size = 1.2)+
  theme(legend.position = "bottom")

ggsave(filename = "SBS_live_trees_carbonRecovery.jpg",
       path = file.path(out_path), device='jpeg', dpi=1000)


#ICH Figure 6B ----
LineValue_DC <- mean(Baseline_DC$MgHa_obs)

ggplot(NULL,
       aes(x = Year, y = MgHa, fill = Treatment, group = Treatment)) +
  geom_line(data = MSL_trees_dc_sum, aes(col = Treatment), size = 1.2) +
  scale_color_manual(
    values = c("#F0C808","#6C4191", "#66BBBB", "#DD4444"),
    breaks = c("NH","LR", "HR", "CC"),
    labels = c("No harvest","High retention", "Medium retention", "No retention")
  ) +
  scale_fill_manual(
    values = c("#F0C808","#6C4191", "#66BBBB", "#DD4444"),
    breaks = c("NH","LR", "HR", "CC"),
    labels = c("No harvest","High retention", "Medium retention", "No retention")
  ) +
  coord_cartesian(ylim = c(0, 250)) +
  labs(
    x = "Year",
    y = "Live carbon (Mg/ha)",
    col = "Treatment",
    fill = "Treatment",
    shape = "Treatment"
  ) +
  geom_ribbon(
    data = MSL_trees_dc_sum,
    aes(ymin = MgHa - ci, ymax = MgHa + ci),
    alpha = 0.1,
    linetype = "solid",
    color = "grey"
  ) +
  geom_point(
    data = FSL_trees_dc,
    aes(shape = Treatment),
    size = 1 ,
    position = position_dodge(width = 3)
  )+
  scale_shape_manual(
    values = c(24, 23, 21, 25),
    breaks = c("NH","LR", "HR", "CC"),
    labels = c("No harvest","High retention", "Medium retention", "No retention")
  )+
  annotate("segment", x = 1992, xend = 2092, y = LineValue_DC, 
           yend = LineValue_DC, color = "gray", lty = 2, size = 1.2)+
  theme(legend.position = "bottom")+
  guides(color = guide_legend(title.position = "top", title.hjust = 0.5))+
  guides(color = guide_legend(override.aes = list(size = 5)))

ggsave(filename = "ICH_live_trees_carbonRecovery.jpg",
       path = file.path(out_path), device='jpeg', dpi=1000)



