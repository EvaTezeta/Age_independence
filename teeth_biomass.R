# Data prep ----------------------------------------------------

library(readxl)
library(ggplot2)
library(dplyr)

df <- read_excel("immatures_teeth_biomass.xlsx")

df_clean <- df[!is.na(df$TL) & !is.na(df$Total) & !is.na(df$NCC) & !is.na(df$Teeth) & df$Total != 0, ]
df_clean$Teeth <- factor(df_clean$Teeth)
df_clean$Mm <- factor(df_clean$Mm)
df_clean$NCC <- factor(df_clean$NCC)

# Biomass per length with teeth ----------------------------------------------------

# Scatterplot without log transformation
ggplot(df_clean, aes(x = TL, y = Total, color = Teeth)) +
  geom_point(size = 2, alpha = 0.8) +
  scale_color_manual(values = c("0" = "#2196F3", "1" = "#FF9800", "2" = "#E53935")) +
  labs(x = "Total length (cm)", y = "Total biomass", color = "Teeth", title = "Harbour porpoise length and biomass")

# Plot with log transformation - with set y axis
ggplot(df_clean, aes(x = TL, y = Total, color = Teeth)) +
  geom_point(size = 2, alpha = 0.8) +
  scale_y_continuous(trans = "sqrt", breaks = c(0, 100, 500, 1000, 2500, 5000, 8000)) +
  scale_color_manual(values = c("0" = "#2196F3", "1" = "#FF9800", "2" = "#E53935")) +
  labs(x = "Total length (cm)", y = "Total biomass (log1p)", color = "Teeth")

# Plot with sqrt log transformation and trend line
ggplot(df_clean, aes(x = TL, y = Total, color = Teeth)) +
  geom_point(size = 2, alpha = 0.8) +
  geom_smooth(aes(group = 1), method = "lm", se = TRUE, color = "black", linewidth = 1) +
  scale_y_continuous(trans = "sqrt", breaks = c(0, 100, 500, 1000, 2500, 5000, 8000)) +
  scale_color_manual(values = c("0" = "#2196F3", "1" = "#FF9800", "2" = "#E53935")) +
  labs(x = "Total length (cm)", y = "Total biomass (log - sqrt)", color = "Teeth", title = "Harbour porpoise length and log sqrt biomass")

# Plot with log1p log transformation and trend line
ggplot(df_clean, aes(x = TL, y = Total, color = Teeth)) +
  geom_point(size = 2, alpha = 0.8) +
  scale_y_continuous(trans = "log1p", breaks = c(0, 100, 500, 1000, 2500, 5000, 8000)) +
  scale_color_manual(values = c("0" = "#2196F3", "1" = "#FF9800", "2" = "#E53935")) +
  labs(x = "Total length (cm)", y = "Total biomass (log1p)", color = "Teeth", title = "Harbour porpoise length and log1p biomass")

# Plot with log1p log transformation and trend line
ggplot(df_clean, aes(x = TL, y = Total, color = Teeth)) +
  geom_point(size = 2, alpha = 0.8) +
  geom_smooth(aes(group = 1), method = "lm", se = TRUE, color = "black", linewidth = 1) +
  scale_y_continuous(trans = "log1p", breaks = c(0, 100, 500, 1000, 2500, 5000, 8000)) +
  scale_color_manual(values = c("0" = "#2196F3", "1" = "#FF9800", "2" = "#E53935")) +
  labs(x = "Total length (cm)", y = "Total biomass (log1p)", color = "Teeth", title = "Harbour porpoise length and log1p biomass")

# Biomass per length with NCC ----------------------------------------------------

# Plot with log1p log transformation and trend line
ggplot(df_clean, aes(x = TL, y = Total, color = NCC)) +
  geom_point(size = 2, alpha = 0.8) +
  geom_smooth(aes(group = 1), method = "lm", se = TRUE, color = "black", linewidth = 1) +
  scale_y_continuous(trans = "log1p", breaks = c(0, 100, 500, 1000, 2500, 5000, 8000)) +
  labs(x = "Total length (cm)", y = "Total biomass (log1p)", color = "NCC", title = "Harbour porpoise length and log1p biomass")

ggplot(df_clean, aes(x = TL, y = Total, color = as.numeric(as.character(NCC)))) +
  geom_point(size = 2, alpha = 0.8) +
  #geom_smooth(aes(group = 1), method = "lm", se = TRUE, color = "black", linewidth = 1) +
  scale_y_continuous(trans = "log1p", breaks = c(0, 100, 500, 1000, 2500, 5000, 8000)) +
  scale_color_gradient(low = "green", high = "red", breaks = 1:6, labels = 1:6) +
  labs(x = "Total length (cm)", y = "Total biomass (log1p)", color = "NCC", title = "Harbour porpoise length and log1p biomass")



# Biomass per month ----------------------------------------------------

# Scatterplot with log transformation
ggplot(df_clean, aes(x = Mm, y = Total, color = Teeth)) +
  geom_point(size = 2, alpha = 0.8) +
  scale_color_manual(values = c("0" = "#2196F3", "1" = "#FF9800", "2" = "#E53935")) +
  scale_y_continuous(trans = "log1p", breaks = c(0, 100, 500, 1000, 2500, 5000, 8000)) +
  labs(x = "Total length (cm)", y = "Total biomass", color = "Teeth", title = "Biomass (log1p) per month")


# MEDD per length ----------------------------------------------------

# Scatterplot
ggplot(df_clean, aes(x = TL, y = MEDD, color = Teeth)) +
  geom_point(size = 2, alpha = 0.8) +
  scale_color_manual(values = c("0" = "#2196F3", "1" = "#FF9800", "2" = "#E53935")) +
  labs(x = "Total length (cm)", y = "MEDD", color = "Teeth")

# Scatterplot
ggplot(df_clean, aes(x = TL, y = MEDD, color = Teeth)) +
  geom_point(size = 2, alpha = 0.8) +
  geom_smooth(aes(group = 1), method = "lm", se = TRUE, color = "black", linewidth = 1) +
  scale_color_manual(values = c("0" = "#2196F3", "1" = "#FF9800", "2" = "#E53935")) +
  labs(x = "Total length (cm)", y = "MEDD", color = "Teeth")

# MEDD per month ----------------------------------------------------

# Scatterplot with log transformation
ggplot(df_clean, aes(x = Mm, y = MEDD, color = Teeth)) +
  geom_point(size = 2, alpha = 0.8) +
  scale_color_manual(values = c("0" = "#2196F3", "1" = "#FF9800", "2" = "#E53935")) +
  labs(x = "Total length (cm)", y = "MEDD", color = "Teeth", title = "MEDD per month")


# MEDD X biomass ----------------------------------------------------

ggplot(df_clean, aes(x = MEDD, y = Total, color = Teeth)) +
  geom_point(size = 2, alpha = 0.8) +
  geom_smooth(aes(group = 1), method = "lm", se = TRUE, color = "black", linewidth = 1) +
  scale_y_continuous(trans = "log1p", breaks = c(0, 100, 500, 1000, 2500, 5000, 8000)) +
  scale_color_manual(values = c("0" = "#2196F3", "1" = "#FF9800", "2" = "#E53935")) +
  labs(x = "MEDD", y = "Total biomass (log1p)", color = "Teeth", title = "MEDD and total biomass (log1p)")


