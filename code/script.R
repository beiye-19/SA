library(readxl)
survivalA <- read_excel("C:/R/survivalA.xlsx")
View(survivalA)
library(survival)
library(survminer)
fit <- survfit(Surv(time, status) ~ double, data = survivalA)
log_rank <- survdiff(Surv(time, status) ~ double, data = survivalA)
log_rank
p_value <- 1 - pchisq(log_rank$chisq, length(log_rank$n) - 1)
p_value
plot <- ggsurvplot(
  fit,
  fun = "event",               
  conf.int = TRUE,               
  risk.table = TRUE,             
  risk.table.y.text = FALSE,
  ylim = c(0, 1),
  break.y.by = 0.2, 
  pval = TRUE, 
  pval.method = TRUE, 
  pval.coord = c(1000, 0.2), 
  pval.size = 3, 
  pval.method.coord = c(1000, 0.25), 
  pval.method.size = 3,
  palette = c("#8BABD3", "#ADDEAD"), 
  xlab = "Days post-treatment",
  ylab = "HBsAg loss, %",
  legend.title = "Cohort B",
  legend = c(0.8, 0.9),         
  legend.labs = c("HBsAg+HBsAb-", "HBsAg+HBsAb+"),
  ggtheme = theme_survminer() +
    theme(
      plot.title = element_text(hjust = 0.5),
      axis.title.y = element_text(margin = margin(r = 5)),
      legend.text = element_text(size = 8), 
      legend.title = element_text(size = 8, face = "bold"), 
      legend.key.size = unit(0.6, "cm") 
    )
)
plot

