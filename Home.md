Зачетный проект по R Босов Дмитрий

```{r setup, include=FALSE}
knitr::opts_chunk$set(echo = TRUE)
```


### Скачиваю доту  и подгружаю все необходимые библиотеки:


```{r, warning=FALSE}
library(tidyverse)
library(scales)
library(superml)
library(mccr)
library(MLmetrics)
dota_frame = read.csv('tb_pro_players_matches.csv')
```


### Небольшое саммари по структуре датасета:

### Каждая строка - это отдельно взятая игра профессиональной команды из Dota 2 за период с начала 2019 года по середину 2021 года. 
 
### Логически можно разделить строку на 3 части:

### Информация об игре: id матча, когда его сыграли и результат.

### В оставших столбцах уже нет информации об игре, там предоставлена информация по команде сил Света и Тьмы за последние полгода: сколько игр они сыграли, сколько в среднем добивали крипчиков и убивали героев, а также каких именно героев они брали (то есть их пул - набор героев, на котором способны играть люди из команды).

 Узнаем размер датасета:
```{r}
dim(dota_frame) 
```
Output: [1] 47150   317

### У нас есть 47150 игр.

### Посмотрим, сколько NA у нас в столбце, содержащем информацию об результате игры:

```{r}
sum(is.na(dota_frame$radiant_win))
```

Output: [1] 0

### Было бы странно увидеть там хоть один NA.

### Теперь с помощью теста пропорций узнаем, кто же чаще выигрывает:

```{r}

prop.test(x = sum(dota_frame$radiant_win == 'True'), n = dim(dota_frame)[1])
```
Output:

```
1-sample proportions test with continuity correction

data:  sum(dota_frame$radiant_win == "True") out of dim(dota_frame)[1], null probability 0.5
X-squared = 80.73, df = 1, p-value < 2.2e-16
alternative hypothesis: true p is not equal to 0.5
95 percent confidence interval:
 0.5161785 0.5252179
sample estimates:
        p 
0.5206999 
```


### Интересный результат. Выходит, что силы Света выигрывают чаще.

### Теперь посмотрим сколько у нас NA в других столбцах. Построем гистограмму, характеризующую то, сколько пропущенных значений в каждой строке:

```{r}
hist(rowSums(is.na(dota_frame)))
```

![3](https://sun9-4.userapi.com/impg/8RwmU5-YJ2N6eVrnorO3WgB4ygo9mUtrjzTBcw/7E0iOiZoEUU.jpg?size=700x432&quality=96&sign=f629bf4262f45eb3375bcf25c42c2a1c&type=album)

### Интересно. Если знать структуру данных, то можно понять, почему прощенные значения имеют именно такое распределение. У нас есть около 120 столбцов с героями и если нет информациии хоть по одному из них, то скорее всего у нас нет информации ни по какому из 120 героев, которых раннее выбирала команда. Также могут быть прощенные значения в характеристике игры. Тут логика похожая. Посмотри на то, в каких столбцах больше всего NA:

```{r}
values <- sort(colSums(is.na(dota_frame)))
tail(values, 40)
```

```{r}
 duration_avg_lose_r      duration_avg_lose_d       duration_avg_win_r       duration_avg_win_d 
                    3392                     3475                     3782                     3806 
   actions_per_min_avg_d      ancient_kills_avg_d      buyback_count_avg_d      courier_kills_avg_d 
                   18609                    18609                    18609                    18609 
        hero_kills_avg_d         lane_kills_avg_d necronomicon_kills_avg_d      neutral_kills_avg_d 
                   18609                    18609                    18609                    18609 
    observer_kills_avg_d      observer_uses_avg_d       roshan_kills_avg_d       sentry_kills_avg_d 
                   18609                    18609                    18609                    18609 
       sentry_uses_avg_d        tower_kills_avg_d    actions_per_min_avg_r      ancient_kills_avg_r 
                   18609                    18609                    18630                    18630 
     buyback_count_avg_r      courier_kills_avg_r         hero_kills_avg_r         lane_kills_avg_r 
                   18630                    18630                    18630                    18630 
necronomicon_kills_avg_r      neutral_kills_avg_r     observer_kills_avg_r      observer_uses_avg_r 
                   18630                    18630                    18630                    18630 
      roshan_kills_avg_r       sentry_kills_avg_r        sentry_uses_avg_r        tower_kills_avg_r 
                   18630                    18630                    18630                    18630 
   lane_efficiency_avg_d    lane_efficiency_avg_r  purchase_tpscroll_avg_d  purchase_tpscroll_avg_r 
                   28256                    28459                    38556                    38687 
     kills_per_min_avg_d      kills_per_min_avg_r          isRadiant_avg_r          isRadiant_avg_d 
                   44219                    44228                    47150                    47150 
```

### Многие игроки имеют закрытые профили и именно поэтому может быть недоступна какая-то информация по их бывшим играм,а просматривать больше 40 тысяч матчей автор не стал и просто оставил эти значения пропущенными.

### Теперь объединю информацию по героям и создам нескольуо датасетов, с которыми было бы удобнее работать. Удалю 36 столбцов, так как меня не интересует сколько крипов или героев ибавала команда. Этот параметр примерно одинаковых у проигравшей и пробедившей команды, меня в данной работе интересовали скорее герои, которых выбирали:

```{r}
dota_frame_filter_2 <- dota_frame %>%
  dplyr::select(!(names(tail(values, 36)))) %>%
  na.omit() %>%
  filter(freq_r > 50) %>%
  filter(freq_d > 50)

dota_radiant <- dota_frame_filter_2 %>%
  dplyr::select(ends_with('_r'))

dota_dire <- dota_frame_filter_2 %>%
  dplyr::select(ends_with('_d'))



dota_dire_heroes <- dota_dire %>%
  dplyr::select(starts_with('hero'))
dota_dire_heroes <- dplyr::select(dota_dire_heroes, !c(colnames(dota_dire_heroes))[1:2])
dota_radiant_heroes <- dota_radiant %>%
  dplyr::select(starts_with('hero'))
dota_radiant_heroes <- dplyr::select(dota_radiant_heroes, !c(colnames(dota_radiant_heroes))[1:2])
colnames(dota_radiant_heroes) <- colnames(dota_dire_heroes)
dota_heroes <- rbind(dota_dire_heroes, dota_radiant_heroes)
dota_heroes <- as.data.frame(dota_heroes)

restr_avg_d <- function(x){
  substring(x, 1, nchar(x) - 6)
}

colnames(dota_heroes) <-restr_avg_d(colnames(dota_heroes))
dota_heroes <- ifelse(dota_heroes > 0, 1, 0)
dota_heroes <- as.data.frame(dota_heroes)
```

### В исходном датасете была информация об частоте появления героя в игре. Заменил значения на 1 и 0 по принципу, был он или нет.

### Посмотрим на распределение героев в пуле команд:

```{r}
dota_test <- dota_heroes %>%
  unique()

dota_test <- as.data.frame(dota_test)


summa <- rowSums(dota_test)
summa <- as.data.frame(summa)

dota_test_go <- dota_test[summa > 82 & summa < 92 , ]

library(ggthemes)
ggplot(summa, aes(x=summa)) + 
 geom_density(alpha=.2, kernel = '', fill = '#9A6AD6')+
 theme_wsj(color = 'white')+ scale_colour_wsj("colors6")+
  ggtitle("Heroes pull")

```

![](https://sun9-36.userapi.com/impg/OlrYIxPpM2nqKffJtRNy3R_C_VX-k_yomrkLeQ/FiluHa889uM.jpg?size=700x432&quality=96&sign=71bf0e3571642b894a658220af1cdea2&type=album)

### Следующим шагом будет проверка на независимость героев в пуле какой-то команды. Я взял дву пары героев для этого теста. 

### Я взял двух очень специфических героев: Тинкер и Инвокер. Эти персонажи очень сложные и порою требуется нажать около 30 кнопок за 10 секунд, что требует большого количества тренировок.

### Интересно, если у команды есть игрок на каком-то из этих героев, то влияет ли это как-то на появление другого: 


```{r}
invok_tinker <-table(dota_test_go$hero_74, dota_test_go$hero_34)
fisher.test(invok_tinker)
invok_tinker
```

Output:

```
Fisher's Exact Test for Count Data

data:  invok_tinker
p-value = 0.1565
alternative hypothesis: true odds ratio is not equal to 1
95 percent confidence interval:
 0.9408499 1.4517288
sample estimates:
odds ratio 
  1.166252 

   
       0    1
  0  533  137
  1 1788  536
```

### Недостаточно оснований говорить, что зависимость есть.

### Теперь посмотрим на другую пару героев: Пудж и течис(минёр). Первый является самым популярным героем в доте, а второй отличается своим стилем игры. Честно говоря, это два моих самых нелюбимых героя. Посмотрим, есть ли зависимость в их случае:

```{r}
buchka_techka <-table(dota_test_go$hero_14, dota_test_go$hero_105)
chisq.test(buchka_techka)
buchka_techka
```

```
Pearson's Chi-squared test with Yates' continuity correction

data:  buchka_techka
X-squared = 12.306, df = 1, p-value = 0.0004515

   
       0    1
  0 2134  209
  1  562   89
```

### Зависимость есть. Отлично! 

### Следующее что я придумал - это посмотреть на распределение числа профессиональных матчей по месяцам. Интересно, если ли зависимость от того, если ли в этом месяце какой-то крупный турнир или нет. Я ожидаю, что во время крупных турниров не проводится ничего другогои число матчей должно быть меньше. Построем гистограмму:

```{r}
time_play_dotka <- strptime(dota_frame$dt_match, format = "%Y-%m-%d")
time_play_dotka <- as.data.frame(time_play_dotka)
colnames(time_play_dotka) <- 'Date'
time_play_dotka$Date <- as.Date(time_play_dotka$Date)
ggplot(time_play_dotka, aes(x=Date)) + geom_histogram(binwidth=30, colour="white", fill = "#8000ff") +
       scale_x_date(labels = date_format("%Y-%b")) +
       ylab("Frequency") + xlab("Year and Month") +
       theme_bw() + geom_vline(xintercept = as.Date(c("2019-08-20", "2020-01-10", "2021-03-30")), linetype = "solid", color = 'red', size=1.5) 

```

![](https://sun9-1.userapi.com/impg/uuSOdoA_ZXW1B0vaa2YoQQEM7NWa74DQRs9EWw/AESJkaq11QI.jpg?size=700x432&quality=96&sign=7217d6a07bbf86cbf23bc6951a3e3016&type=album)

### Красными линиями обозначены крупные турниры. Информайцию о них я взял отсюда: https://liquipedia.net/dota2/Tier_1_Tournaments

### Условие, по которому я выбрал именно эти 3 турнира простое - турнир должен быть не менее чем для 16 команд. Таких турниров было 4, но первый турнир в начале сезона обычно играется слабыми командами по ряду причин и не воспринимается как крупный, поэтому я решил взять только три.

### Посмотрим, есть ли разница между месяцами, в которых есть турниры и в которых этих турниров нет:

```{r}
lol <-seq(as.Date("2018-12-31"),as.Date("2021-06-18"),by=30)

ranges = paste(head(lol,-1), lol[-1], sep=" - ")

freq   = hist(time_play_dotka$Date, breaks=lol, include.lowest=TRUE, plot=FALSE)

smth <- data.frame(range = ranges, frequency = freq$counts)

ramzes <- smth[c(8,13,28),]
no_ramzes <- smth %>% anti_join(ramzes)
wilcox.test(ramzes$frequency, no_ramzes$frequency)
```

```
Joining, by = c("range", "frequency")

	Wilcoxon rank sum exact test

data:  ramzes$frequency and no_ramzes$frequency
W = 8, p-value = 0.0202
alternative hypothesis: true location shift is not equal to 0
```

### Разница действительно есть. Замечательно.

### А теперь попробуем научиться предсказывать пуджа:


### Красивый.

### Хочу научиться предсказывать, если у команды в пуле пудж, на основе остальных ~120 героев. Как и полагается, разобью данные на обучающую выборку и тестовую в отношении 3:1:

```{r}

smp_size <- floor(0.75 * nrow(dota_test))
set.seed(18012002)
train_ind <- sample(seq_len(nrow(dota_test)), size = smp_size)

X_train <- as.data.frame(dota_test[train_ind, ])
X_test <-  as.data.frame(dota_test[-train_ind, ])
```

### Теперь нужно было выбрать модель. Не хочется применять тут нейросети, давно хотел попрактиковаться с градиентным бустингом. Модель XGBoot появилась не так давно (2016 год), но сразу заявил о себе, как о очень сильном алгоритме машинного обучения. Попробую использовать именно его.

```{r}
set.seed(42)
XGB <- XGBTrainer$new(n_estimators = 100, max_depth = 5)
XGB$fit(X_train, "hero_14")
pred <- ifelse(XGB$predict(X_test) > 0.5 , 1, 0)
mean(pred == X_test$hero_14)
F1_Score(y_true = X_test$hero_14, y_pred = pred, positive = 1)
Precision(y_true = X_test$hero_14, y_pred = pred, positive = 1)
Recall(y_true = X_test$hero_14, y_pred = pred, positive = 1)
mccr(X_test$hero_14, pred)

```

```
[1] 0.956273 # mean
[1] 0.9156816 # F1_Score
[1] 0.9251592 # Precision
[1] 0.9063963 # Recall
[1] 0.8862533 # mccr
```


### Очень интересно. Вообще бучка для профессиональных игроков очень специфический герой и берут его далеко не все. Взглянем на самых выжных для модели героев, благодаря которым удаётся понять, играет ли команда с мясником:

```{r}
XGB$show_importance(type = 'plot', topn = 5)
```

![](https://sun9-63.userapi.com/impg/rauFeQK6CnVkvnIHftTrmbsYkeq4R1t6sI14bg/We0icYs9YLs.jpg?size=700x432&quality=96&sign=f7e46a5295d0ea3cba61646af5ac620d&type=album)
### Класс. На докладе могу попробовать объяснить почемуэ ти герои вносят вклад, но это связано с игрой и игроками в частности.

### Выводы:
### 1 - Силы Света побеждают чаще
### 2 - Наличие в пуле течки и бучки - события зависимые, а вот наличие инвокера и тинкера - независимые.
### 3 - Во время крупных турниров проводится меньшее количество киберспортивных матчей.
### 4 - Была обучена модель градиентного бустинга, которая смогла угадывать пуджа F1 score = 0.926. Важно, что точность не лучший показатель (точность в плане % удачных предсказаний), так как пуджа в пуле имеют 30% команд и модель предсказывающая только его отсутсвие в пуле справлялась бы с этим в 70% случааев, что могло бы создать ложное ощущение в успешности модели.


