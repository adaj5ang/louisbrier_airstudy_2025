install.packages("dplyr")
install.packages("ggpubr")
install.packages("officer")
install.packages("flextable")


samples <- read.delim("samplingv3.tsv")

samples_df <- data.frame(
  location = rep(c(samples$Location)),
  intervention = rep(c("off", "on"), each = 45),
  CFUs = c(samples$OFF, samples$ON)
)

library(dplyr)
library(officer)
library(flextable)

summary_table <- 
group_by(samples_df, location, intervention) %>%
  summarise(
    count  = n(),
    median = median(CFUs, na.rm = TRUE),
    mean   = mean(CFUs, na.rm = TRUE),
    IQR    = IQR(CFUs, na.rm = TRUE),
  ) %>%
  mutate(
    across(c(median, mean, IQR), ~ round(.x, 2)),
    median_IQR = paste0(median, " ± ", IQR)
  ) %>%
  select(location, intervention, count, mean, median_IQR)

knitr::kable(summary_table)

ft <- flextable::flextable(summary_table)

doc <- read_docx() %>%
  body_add_flextable(ft)

print(doc, target = "summary_table.docx")


library("ggpubr")
ggplot(samples_df, aes(x = intervention, y = CFUs, fill = intervention)) +
  geom_boxplot() +
  facet_wrap(~location) +
  labs(x = "Intervention", y = expression(CFUs/m^2/h)) +
  theme(axis.text.x = element_text(hjust = 1, size = 12),
        axis.text.y = element_text(size = 12),
        axis.title = element_text(size = 12),
        legend.title = element_text(size = 12),
        legend.text = element_text(size = 12),
        strip.text = element_text(size = 12)
        )

CFUs_off <- filter(samples_df, intervention == "off")
CFUs_on <- filter(samples_df, intervention == "on")

soiled_off <- CFUs_off$CFUs[CFUs_off$location == "Soiled Utility"]
dining_off <- CFUs_off$CFUs[CFUs_off$location == "SCU Dining"]
lounge_off <- CFUs_off$CFUs[CFUs_off$location == "SCU Lounge"]

soiled_on <- CFUs_on$CFUs[CFUs_on$location == "Soiled Utility"]
dining_on <- CFUs_on$CFUs[CFUs_on$location == "SCU Dining"]
lounge_on <- CFUs_on$CFUs[CFUs_on$location == "SCU Lounge"]

res_soiled <- wilcox.test(soiled_off, soiled_on, alt = "greater", exact = FALSE, paired=TRUE)

res_dining <- wilcox.test(dining_off, dining_on, alt = "greater", exact = FALSE, paired=TRUE)

res_lounge <- wilcox.test(lounge_off, lounge_on, alt = "greater", exact = FALSE, paired=TRUE)

cat("soiled: ",res_soiled$p.value,"\n", 
    "dining: ", res_dining$p.value,"\n",
    "lounge: ",res_lounge$p.value)

ggdensity(samples_df$CFUs, 
          main = "Density plot of CFUs",
          xlab = "CFUs")

shapiro.test(soiled_off)
shapiro.test(dining_off)
shapiro.test(lounge_off)
shapiro.test(soiled_on)
shapiro.test(dining_on)
shapiro.test(lounge_on)

soiledoff_log <- log(soiled_off)
diningoff_log <- log(dining_off)
loungeoff_log <- log(lounge_off)
soiledon_log <- log(soiled_on)
diningon_log <- log(dining_on)
loungeon_log <- log(lounge_on)

shapiro.test(soiledoff_log)
shapiro.test(diningoff_log)
shapiro.test(loungeoff_log)
shapiro.test(soiledon_log)
shapiro.test(diningon_log)
shapiro.test(loungeon_log)

soiledoff_sqrt <- sqrt(soiled_off)
diningoff_sqrt <- sqrt(dining_off)
loungeoff_sqrt <- sqrt(lounge_off)
soiledon_sqrt  <- sqrt(soiled_on)
diningon_sqrt  <- sqrt(dining_on)
loungeon_sqrt  <- sqrt(lounge_on)

shapiro.test(soiledoff_sqrt)
shapiro.test(diningoff_sqrt)
shapiro.test(loungeoff_sqrt)
shapiro.test(soiledon_sqrt)
shapiro.test(diningon_sqrt)
shapiro.test(loungeon_sqrt)

t.test(soiledoff_sqrt, soiledon_sqrt, paired=TRUE)
t.test(diningoff_sqrt, diningon_sqrt, paired=TRUE)
t.test(loungeoff_sqrt, loungeon_sqrt, paired=TRUE)