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
length_biomass <- ggplot(df_clean, aes(x = TL, y = Total, color = Teeth)) +
                    geom_point(size = 2, alpha = 0.8) +
                    scale_color_manual(values = c("0" = "#2196F3", "1" = "#008000", "2" = "#E53935")) +
                    labs(x = "Total length (cm)", y = "Total biomass", color = "Teeth", title = "Harbour porpoise length and biomass")

# Save the plot
ggsave("~/Desktop/PhD/Chapters/3 - Repro/Dieet/Teeth - scripts/Graphs/Length_Biomass.jpg", 
       plot = length_biomass, width = 7, height = 6, dpi = 300)

# Plot with log transformation - with set y axis
length_biomass_sqrt <- ggplot(df_clean, aes(x = TL, y = Total, color = Teeth)) +
                        geom_point(size = 2, alpha = 0.8) +
                        scale_y_continuous(trans = "sqrt", breaks = c(0, 100, 500, 1000, 2500, 5000, 8000)) +
                        scale_color_manual(values = c("0" = "#2196F3", "1" = "#008000", "2" = "#E53935")) +
                        labs(x = "Total length (cm)", y = "Total biomass (log1p)", color = "Teeth", title = "Harbour porpoise length and log sqrt biomass")

# Save the plot
ggsave("~/Desktop/PhD/Chapters/3 - Repro/Dieet/Teeth - scripts/Graphs/Length_Biomass_sqrt.jpg", 
       plot = length_biomass_sqrt, width = 7, height = 6, dpi = 300)


# Plot with sqrt log transformation and trend line
length_biomass_sqrt_line <- ggplot(df_clean, aes(x = TL, y = Total, color = Teeth)) +
                              geom_point(size = 2, alpha = 0.8) +
                              geom_smooth(aes(group = 1), method = "lm", se = TRUE, color = "black", linewidth = 1) +
                              scale_y_continuous(trans = "sqrt", breaks = c(0, 100, 500, 1000, 2500, 5000, 8000)) +
                              scale_color_manual(values = c("0" = "#2196F3", "1" = "#008000", "2" = "#E53935")) +
                              labs(x = "Total length (cm)", y = "Total biomass (log - sqrt)", color = "Teeth", title = "Harbour porpoise length and log sqrt biomass")

# Save the plot
ggsave("~/Desktop/PhD/Chapters/3 - Repro/Dieet/Teeth - scripts/Graphs/Length_Biomass_sqrt_line.jpg", 
       plot = length_biomass_sqrt_line, width = 7, height = 6, dpi = 300)

# Plot with log1p log transformation
length_biomass_log <- ggplot(df_clean, aes(x = TL, y = Total, color = Teeth)) +
                        geom_point(size = 2, alpha = 0.8) +
                        scale_y_continuous(trans = "log1p", breaks = c(0, 100, 500, 1000, 2500, 5000, 8000)) +
                        scale_color_manual(values = c("0" = "#2196F3", "1" = "#008000", "2" = "#E53935")) +
                        labs(x = "Total length (cm)", y = "Total biomass (log1p)", color = "Teeth", title = "Harbour porpoise length and log1p biomass")

# Save the plot
ggsave("~/Desktop/PhD/Chapters/3 - Repro/Dieet/Teeth - scripts/Graphs/Length_Biomass_log.jpg", 
       plot = length_biomass_log, width = 7, height = 6, dpi = 300)

# Plot with log1p log transformation and trend line
length_biomass_log_line <- ggplot(df_clean, aes(x = TL, y = Total, color = Teeth)) +
                            geom_point(size = 2, alpha = 0.8) +
                            geom_smooth(aes(group = 1), method = "lm", se = TRUE, color = "black", linewidth = 1) +
                            scale_y_continuous(trans = "log1p", breaks = c(0, 100, 500, 1000, 2500, 5000, 8000)) +
                            scale_color_manual(values = c("0" = "#2196F3", "1" = "#008000", "2" = "#E53935")) +
                            labs(x = "Total length (cm)", y = "Total biomass (log1p)", color = "Teeth", title = "Harbour porpoise length and log1p biomass")

# Save the plot
ggsave("~/Desktop/PhD/Chapters/3 - Repro/Dieet/Teeth - scripts/Graphs/Length_Biomass_log_line.jpg", 
       plot = length_biomass_log_line, width = 7, height = 6, dpi = 300)


# Biomass per length with NCC ----------------------------------------------------

# Plot with log1p log transformation and trend line
length_biomass_ncc <- ggplot(df_clean, aes(x = TL, y = Total, color = NCC)) +
                geom_point(size = 2, alpha = 0.8) +
                geom_smooth(aes(group = 1), method = "lm", se = TRUE, color = "black", linewidth = 1) +
                scale_y_continuous(trans = "log1p", breaks = c(0, 100, 500, 1000, 2500, 5000, 8000)) +
                labs(x = "Total length (cm)", y = "Total biomass (log1p)", color = "NCC", title = "Harbour porpoise length and log1p biomass")

# Save the plot
ggsave("~/Desktop/PhD/Chapters/3 - Repro/Dieet/Teeth - scripts/Graphs/Length_Biomass_NCC.jpg", 
       plot = length_biomass_ncc, width = 7, height = 6, dpi = 300)

length_biomass_ncc_log <- ggplot(df_clean, aes(x = TL, y = Total, color = as.numeric(as.character(NCC)))) +
                            geom_point(size = 2, alpha = 0.8) +
                            #geom_smooth(aes(group = 1), method = "lm", se = TRUE, color = "black", linewidth = 1) +
                            scale_y_continuous(trans = "log1p", breaks = c(0, 100, 500, 1000, 2500, 5000, 8000)) +
                            scale_color_gradient(low = "green", high = "red", breaks = 1:6, labels = 1:6) +
                            labs(x = "Total length (cm)", y = "Total biomass (log1p)", color = "NCC", title = "Harbour porpoise length and log1p biomass")


# Save the plot
ggsave("~/Desktop/PhD/Chapters/3 - Repro/Dieet/Teeth - scripts/Graphs/Length_Biomass_NCC_log.jpg", 
       plot = length_biomass_ncc_log, width = 7, height = 6, dpi = 300)


# Biomass per month ----------------------------------------------------

# Scatterplot with log transformation
biomass_month <- ggplot(df_clean, aes(x = Mm, y = Total, color = Teeth)) +
                  geom_point(size = 2, alpha = 0.8) +
                  scale_color_manual(values = c("0" = "#2196F3", "1" = "#FF9800", "2" = "#E53935")) +
                  scale_y_continuous(trans = "log1p", breaks = c(0, 100, 500, 1000, 2500, 5000, 8000)) +
                  labs(x = "Total length (cm)", y = "Total biomass", color = "Teeth", title = "Biomass (log1p) per month")

# Save the plot
ggsave("~/Desktop/PhD/Chapters/3 - Repro/Dieet/Teeth - scripts/Graphs/Biomass_Month.jpg", 
       plot = biomass_month, width = 7, height = 6, dpi = 300)


# MEDD per length ----------------------------------------------------

# Scatterplot
length_MEDD <- ggplot(df_clean, aes(x = TL, y = MEDD, color = Teeth)) +
                geom_point(size = 2, alpha = 0.8) +
                scale_color_manual(values = c("0" = "#2196F3", "1" = "#FF9800", "2" = "#E53935")) +
                labs(x = "Total length (cm)", y = "MEDD", color = "Teeth", title = "Harbour porpoise length and MEDD")

# Save the plot
ggsave("~/Desktop/PhD/Chapters/3 - Repro/Dieet/Teeth - scripts/Graphs/Length_MEDD.jpg", 
       plot = length_MEDD, width = 7, height = 6, dpi = 300)


# Scatterplot
length_MEDD_line <- ggplot(df_clean, aes(x = TL, y = MEDD, color = Teeth)) +
                      geom_point(size = 2, alpha = 0.8) +
                      geom_smooth(aes(group = 1), method = "lm", se = TRUE, color = "black", linewidth = 1) +
                      scale_color_manual(values = c("0" = "#2196F3", "1" = "#FF9800", "2" = "#E53935")) +
                      labs(x = "Total length (cm)", y = "MEDD", color = "Teeth", title = "Harbour porpoise length and MEDD")

# Save the plot
ggsave("~/Desktop/PhD/Chapters/3 - Repro/Dieet/Teeth - scripts/Graphs/Length_MEDD_line.jpg", 
       plot = length_MEDD_line, width = 7, height = 6, dpi = 300)


# MEDD per month ----------------------------------------------------

# Scatterplot with log transformation
MEDD_Month <- ggplot(df_clean, aes(x = Mm, y = MEDD, color = Teeth)) +
                geom_point(size = 2, alpha = 0.8) +
                scale_color_manual(values = c("0" = "#2196F3", "1" = "#FF9800", "2" = "#E53935")) +
                labs(x = "Total length (cm)", y = "MEDD", color = "Teeth", title = "MEDD per month")

# Save the plot
ggsave("~/Desktop/PhD/Chapters/3 - Repro/Dieet/Teeth - scripts/Graphs/MEDD_Month.jpg", 
       plot = MEDD_Month, width = 7, height = 6, dpi = 300)


# MEDD X biomass ----------------------------------------------------

MEDD_biomass <- ggplot(df_clean, aes(x = MEDD, y = Total, color = Teeth)) +
                  geom_point(size = 2, alpha = 0.8) +
                  geom_smooth(aes(group = 1), method = "lm", se = TRUE, color = "black", linewidth = 1) +
                  scale_y_continuous(trans = "log1p", breaks = c(0, 100, 500, 1000, 2500, 5000, 8000)) +
                  scale_color_manual(values = c("0" = "#2196F3", "1" = "#FF9800", "2" = "#E53935")) +
                  labs(x = "MEDD", y = "Total biomass (log1p)", color = "Teeth", title = "MEDD and total biomass (log1p)")

# Save the plot
ggsave("~/Desktop/PhD/Chapters/3 - Repro/Dieet/Teeth - scripts/Graphs/MEDD_biomass.jpg", 
       plot = MEDD_biomass, width = 7, height = 6, dpi = 300)


