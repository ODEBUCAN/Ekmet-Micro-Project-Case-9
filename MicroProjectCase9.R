library(wooldridge)
library(dplyr)
library(stargazer)
library(tidyverse)
setwd("C:/PENTING/RPROG/EKMET case") #pake folder lokal komputer

#dataset
data("gpa2")
databaru <- gpa2 %>%
  mutate(hsize2 = hsize*hsize)

#plot
ggplot(databaru, aes(x = hsize, y = sat)) +
  geom_point(color = "purple") +
  geom_smooth(method = "loess", se = FALSE, color = "red") +
  labs(
    title = "SAT vs Highschool Size",
    x = "Highschool Size (100)",
    y = "SAT"
  ) +
  theme_bw() +
  theme(
    panel.border = element_rect(color = "black", fill = NA, linewidth = 1),
    plot.title = element_text(hjust = 0.5)
  )

#soal 1
reg1 <- lm(sat ~ hsize,
  data = databaru)
reg2 <- lm(sat ~ hsize + hsize2,
           data = databaru)
summary(reg1)
summary(reg2)

b1 <- coef(reg2)["hsize"]
b2 <- coef(reg2)["hsize2"]

#soal 2
tp1 <-abs(b1/(2*(b2)))*100 #kali 100 karena dalam ratusan
tp1

#soal 4
reg3 <- lm(log(sat) ~ hsize,
           data = databaru)
reg4 <- lm(log(sat) ~ hsize + hsize2,
           data = databaru)
summary(reg3)
summary(reg4)

b1new <- coef(reg4)["hsize"]
b2new <- coef(reg4)["hsize2"]

tp2 <-abs(b1new/(2*(b2new)))*100 #kali 100 karena dalam ratusan
tp2

#stargazer tabel regresi
models1 <- list(reg1, reg2)
stargazer(models1,
          title = "Case 9 Answer number 1",
          column.labels = c("hsize only", "with hsize2"),
          covariate.labels = c("hsize", 
                               "hsize2", "Constant"),
          dep.var.labels = "SAT",
          type = "html",
          out = "Kelompok 9.html",           # Open in browser, copy to Word
          digits = 3,
          star.cutoffs = c(0.05, 0.01, 0.001))
models2 <- list(reg3, reg4)
stargazer(models2,
          title = "Case 9 Answer number 4",
          column.labels = c("hsize only", "with hsize2"),
          covariate.labels = c("hsize", 
                               "hsize2", "Constant"),
          dep.var.labels = "log(SAT)",
          type = "text",
          out = "Kelompok 9 (2).html",           # Open in browser, copy to Word
          digits = 3,
          star.cutoffs = c(0.05, 0.01, 0.001))

#ramsey-reset test
library(lmtest)
resettest(reg1, data = databaru, type = 'regressor') #menyatakan butuh variabel linier
resettest(reg2, data = databaru, type = 'regressor') #setelah dimasukkan hasil tidak signifikan artinya memang harus ada hsize2
resettest(reg2, data = databaru, type = 'fitted') #secara keseluruhan masih ada mispesifikasi
resettest(reg4, data = databaru, type = 'fitted') #p-value nya malah lebih kecil artinya lebih mispesifikasi daripada sebelum di log y nya