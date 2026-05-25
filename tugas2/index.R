# Install package
install.packages("ggplot2")
install.packages("dplyr")
install.packages("broom")
install.packages("ggpubr")

# Load package
library(ggplot2)
library(dplyr)
library(broom)
library(ggpubr)

# Import data
# Sesuaikan nama file dengan file kalian
# Contoh:
data <- read_excel("git tugas2.xlsx")

# Histogram variabel kebahagiaan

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
  )

ggplot(data, aes(x = pendapatan, y = kebahagiaan)) +
 geom_point(color = "blue") +
 labs(
    title = "Scatter Plot Pendapatan dan Kebahagiaan",
    x = "Pendapatan",
    y = "Kebahagiaan"
    )

# Membuat model regresi linear
model <- lm(kebahagiaan ~ pendapatan, data = data)

# Menampilkan hasil regresi
summary(model)


# Plot diagnostik regresi
plot(model)

# Visualisasi regresi linear

ggplot(data, aes(x = pendapatan, y = kebahagiaan)) +
  geom_point(color = "blue") +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  stat_regline_equation(
    aes(label = paste(..eq.label.., ..rr.label.., sep = "~~~~"))
  ) +
  labs(
    title = "Regresi Linear Pendapatan terhadap Kebahagiaan",
    x = "Pendapatan",
    y = "Kebahagiaan"
)