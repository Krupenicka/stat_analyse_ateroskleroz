data <- read.table("C:\Users\Александра\Desktop\dataset.txt", header = TRUE)
View(data)

# переименовываю
names(data)[1] <- "Степень_атеросклероза"  
names(data)[2] <- "Пол"                    
names(data)[3] <- "Ранг_CXCL5"             
names(data)[4] <- "ИМТ"                 
names(data)[5] <- "Диабет"                 
names(data)[6] <- "Гиперлипидемия"         
names(data)[7] <- "Гипертензия"

#посчитала сколько мужчин и женщин 
мужчины <- sum(data$Пол == "M")
женщины <- sum(data$Пол == "F")
cat("- Мужчин:", мужчины, "(", round(мужчины/nrow(data)*100, 1), "%)\n")
cat("- Женщин:", женщины, "(", round(женщины/nrow(data)*100, 1), "%)\n")


# распределение атерсклероза по степени
все_степени <- factor(data$Степень_атеросклероза, levels = 0:4)
степени <- table(все_степени)
print(степени)


#сколько людей имеют данное заболевание(N-нет заболевание)
print(table(data$Диабет))
print(table(data$Гиперлипидемия))
print(table(data$Гипертензия))


#получаю описательные характеристики для экспрессии генов
cat("- Среднее:", round(mean(data$Ранг_CXCL5), 2), "\n")
cat("- Минимум:", min(data$Ранг_CXCL5), "\n")
cat("- Максимум:", max(data$Ранг_CXCL5), "\n")
cat("- Медиана:", median(data$Ранг_CXCL5), "\n")


#получаю описательные характеристики для имт
cat("- Среднее:", round(mean(data$ИМТ), 2), "\n")
cat("- Минимум:", round(min(data$ИМТ), 2), "\n")
cat("- Максимум:", round(max(data$ИМТ), 2), "\n")
cat("- Медиана:", round(median(data$ИМТ), 2), "\n")


#первый график в отчете
par(mfrow = c(2, 2))  # 4 графика в одном окне

boxplot(Степень_атеросклероза ~ Пол, data = data,
        main = "Сравнение степени атеросклероза",
        xlab = "Пол",
        ylab = "Степень атеросклероза",
        col = c("pink", "lightblue"))

#я сравниваю по группам м и ж
мужчины_данные <- data[data$Пол == "M", ]
женщины_данные <- data[data$Пол == "F", ]

cat("- У мужчин в среднем:", round(mean(мужчины_данные$Степень_атеросклероза), 2), "\n")
cat("- У женщин в среднем:", round(mean(женщины_данные$Степень_атеросклероза), 2), "\n")

#тест вилкос не требует нормальности
тест_степень <- wilcox.test(Степень_атеросклероза ~ Пол, data = data)
p_val <- round(тест_степень$p.value, 4)
p_val
#получили 4e-04 = 0.0004----->РАЗЛИЧИЯ СТАТИСТИЧЕСКИ ЗНАЧИМЫЕ (p < 0.05)


#второй график в отчете
var_test <- var.test(ИМТ ~ Пол, data = data)
var_test$p.value

#t-критерия Стьюдента
t_test_result <- t.test(ИМТ ~ Пол, 
                        data = data, 
                        var.equal = var_test$p.value > 0.05,
                        conf.level = 0.95)

print(t_test_result)

# Построение боксплота
boxplot(ИМТ ~ Пол, 
        data = data,
        main = "Сравнение ИМТ между женщинами и мужчинами",
        xlab = "Пол",
        ylab = "ИМТ (кг/м²)",
        col = c("pink", "lightblue"),
        border = c("red", "blue"),
        notch = TRUE)  
#3
hist(data$Степень_атеросклероза,
     main = "Степень атеросклероза у пациентов",
     xlab = "Степень (0-4)",
     ylab = "Количество пациентов",
     col = "lightblue",
     breaks = seq(-0.5, 4.5, 1))


#деление через группы риска
data$Группа_риска <- "Высокий"  
data$Группа_риска[data$Степень_атеросклероза <= 3] <- "Средний"
data$Группа_риска[data$Степень_атеросклероза <= 1] <- "Низкий"
print(table(data$Группа_риска))

#теперь сделаю сводку риски по разным болезням
# График: ранг CXCL5 в разных группах риска
boxplot(Ранг_CXCL5 ~ Группа_риска, data = data,
        main = "Ранг CXCL5 в группах риска",
        xlab = "Группа риска",
        ylab = "Ранг CXCL5",
        col = c("lightgreen", "lightyellow", "lightpink"),
        ylim = c(0, 150))

# Тест Шапиро-Уилка по группам
нормальность <- tapply(data$Ранг_CXCL5, data$Группа_риска, shapiro.test)
p_значения <- sapply(нормальность, function(x) round(x$p.value, 4))
результаты <- paste(names(p_значения), ": p =", p_значения)
cat(paste(результаты, collapse = "\n"), "\n")
#по низк и высок распр не норм---> анова не точно. использую крускал тест
тест_CXCL5 <- kruskal.test(Ранг_CXCL5 ~ Группа_риска, data = data)
cat("p-value:", round(тест_CXCL5$p.value, 4), "\n")
#Существуют статистически значимые различия в уровне белка CXCL5 между пациентами с разной степенью риска атеросклероза(0.0021 )



#Проверяю связь гипертензии со степенью атеросклероза
таблица <- table(data$Степень_атеросклероза, data$Гипертензия)
print(таблица)

# Тест хи-квадрат
тест_хи <- chisq.test(таблица)
round(тест_хи$p.value, 4)
#атеросклероз и гипертензия не связаны мкждк собой(0.9744)


# Корреляция Спирмена (не требует нормальности)
корреляция_1 <- cor.test(data$Степень_атеросклероза, data$Ранг_CXCL5, 
                         method = "spearman")
корреляция_2 <- cor.test(data$Степень_атеросклероза, data$ИМТ, 
                         method = "spearman")
round(корреляция_1$estimate, 3)
#Чем ВЫШЕ степень атеросклероза, тем НИЖЕ ранг CXCL5 
round(корреляция_1$p.value, 4)
#корреляция НЕ случайна, а реально существует

library(ggplot2)
library(ggExtra)


p1 <- ggplot(data, aes(x = ИМТ, y = Ранг_CXCL5)) +
  geom_point(aes(col = Гипертензия, size = Степень_атеросклероза), alpha = 0.7) +
  scale_color_manual(
    values = c("N" = "green4", "Y" = "blue"),
    labels = c("Нет" = "Нет", "Да" = "Да"),
    name = "Гипертензия"
  ) +
  labs(
    title = "Влияние ИМТ на ранг CXCL5",
    subtitle = "Из набора данных CAD",
    y = "Ранг CXCL5",
    x = "Индекс массы тела (ИМТ)",
    caption = "Данные о сердечно-сосудистых заболеваниях",
    color = "Гипертензия",
    size = "Класс CAD"
  ) +
  theme(
    panel.background = element_rect(fill = 'khaki'),
    panel.grid.major = element_line(colour = "burlywood", size = 1.5),
    panel.grid.minor = element_line(colour = "tomato", size = 0.25, linetype = "dashed"),
    axis.line.x = element_line(colour = "darkorange", size = 1.5),
    axis.line.y = element_line(colour = "darkorange", size = 1.5),
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
    plot.subtitle = element_text(hjust = 0.5, size = 12),
    plot.caption = element_text(hjust = 1, size = 10),
    legend.position = "right",
    legend.background = element_rect(fill = "wheat", color = "brown"),
    legend.key = element_rect(fill = "wheat")
  )

print(p1)



# График 2: С линиями регрессии и маргинальными гистограммами
p2 <- ggplot(data, aes(x = ИМТ, y = Ранг_CXCL5)) +
  geom_point(aes(col = Гипертензия), size = 2, alpha = 0.7) +
  geom_smooth(aes(col = Гипертензия), method = "lm", se = FALSE) +
  labs(
    title = "Ранг CXCL5 vs ИМТ",
    subtitle = "Влияние гипертензии (цвет точек)",
    y = "Ранг CXCL5",
    x = "Индекс массы тела (ИМТ)",
    caption = "Данные: dataset.txt",
    color = "Гипертензия"
  ) +
  scale_color_manual(
    values = c("N" = "pink", "Y" = "red"),
    labels = c("Нет", "Да"),
    name = "Гипертензия"
  ) +
  theme_minimal()

# Добавляем маргинальные гистограммы
p2_with_margins <- ggMarginal(p2, type = "histogram", fill = "transparent")
print(p2_with_margins)

