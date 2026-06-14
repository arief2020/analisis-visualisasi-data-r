# Install package
# install.packages("ggplot2")
# install.packages("dplyr")
# install.packages("broom")
# install.packages("ggpubr")
# library(readxl)

# revisi a
# install.packages("ggplot2")
# install.packages("dplyr")
# install.packages("broom")
# install.packages("ggpubr")
# install.packages("readxl")

library(ggplot2)
library(dplyr)
library(broom)
library(ggpubr)
library(readxl)

data <- read_excel("tugas2.xlsx")

data$kebahagiaan <- as.numeric(as.character(data$kebahagiaan))

ggplot(data, aes(x = kebahagiaan)) +
  geom_histogram(
    bins = 20,
    fill = "skyblue",
    color = "black"
  ) +
  labs(
    title = "Histogram Variabel Kebahagiaan",
    x = "Kebahagiaan",
    y = "Frekuensi"
  ) +
  theme_minimal()
# end revisi a



# revisi b
ggplot(data,
       aes(x = pendapatan,
           y = kebahagiaan)) +
  geom_point(color = "blue") +
  labs(
    title = "Scatter Plot Pendapatan dan Kebahagiaan",
    x = "Pendapatan",
    y = "Kebahagiaan"
  ) +
  theme_minimal()
  # end revisi b

# c. Regresi linear antara pendapatan dan kebahagiaan
# Membuat model regresi linear
model <- lm(kebahagiaan ~ pendapatan, data = data)

# # Menampilkan hasil regresi
summary(model)


# d. Plot diagnostik regresi
plot(model)


# e. Visualisasi regresi linear (revisi)
ggplot(data,
       aes(x = pendapatan,
           y = kebahagiaan)) +

  # 1. Plot data points
  geom_point(color = "blue") +

  # 2. Garis regresi
  geom_smooth(
    method = "lm",
    se = FALSE,
    color = "red"
  ) +

  # 3. Persamaan regresi
  stat_regline_equation(
    label.x = min(data$pendapatan),
    label.y = max(data$kebahagiaan)
  ) +

  # 4. Judul dan label
  labs(
    title = "Hubungan Pendapatan dan Kebahagiaan",
    x = "Pendapatan",
    y = "Kebahagiaan"
  ) +

  theme_minimal()