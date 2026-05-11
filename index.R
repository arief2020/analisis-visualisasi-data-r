# Soal 1
kecepatan <- c(
4,4,7,7,8,8,9,10,10,11,
11,12,12,12,13,13,13,13,14,14,
14,14,15,15,15,16,16,17,17,17,
17,17,18,18,18,19,19,20,20,20,
20,20,21,22,23,24,24,24,25,25
)

jarak <- c(
2,10,4,20,17,13,18,28,33,18,
26,12,24,22,28,24,32,34,43,24,
30,58,80,20,24,55,35,40,30,44,
50,46,53,70,80,36,46,68,34,48,
50,56,60,64,56,72,90,92,110,85
)

# a. Rata-rata kecepatan
mean_kecepatan <- mean(kecepatan)

# b. Rata-rata jarak
mean_jarak <- mean(jarak)

# c. Standar deviasi jarak
sd_jarak <- sd(jarak)

# print(mean_kecepatan)
# print(mean_jarak)
# print(sd_jarak)


# Soal 2

# a. Scatter Plot
# plot(kecepatan, jarak,
#      main = "Scatter Plot Kecepatan dan Jarak",
#      xlab = "Kecepatan (km/h)",
#      ylab = "Jarak (meter)",
#      pch = 19,
#      col = "blue")

# c. Histogram kecepatan
hist(
  kecepatan,
  main = "Histogram Kecepatan Mobil",
  xlab = "Kecepatan Mobil (km/h)",
  
  col = "lightgreen",
  border = "black"
)

# soal 3
mean_mtk <- 75
sd_mtk <- 10

mean_inggris <- 70
sd_inggris <- 8

# Menghitung Coefficient of Variation (CV)
cv_mtk <- (sd_mtk / mean_mtk) * 100
cv_inggris <- (sd_inggris / mean_inggris) * 100

# Menampilkan hasil
print(cv_mtk)
print(cv_inggris)