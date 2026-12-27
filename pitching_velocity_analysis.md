# Predicting Baseball Pitching Velocity


## Predicting Baseball Pitching Velocity Using Anthropometric Measurements and Field Tests

### Research Question:

How well can body measurements and field tests predict a pitcher’s
velocity?

``` r
library(tidyverse)
library(tinytex)
library(ggplot2)
library(libr)
library(AICcmodavg)
```

#### Understanding the Data

``` r
pitcher <- read.csv("baseball.csv")
#look at data structure
str(pitcher)
```

    'data.frame':   56 obs. of  12 variables:
     $ id          : int  100 102 103 104 105 106 107 108 110 111 ...
     $ height      : num  170 175 188 180 190 ...
     $ int_rotation: num  54.5 53.5 57.5 51.5 32.5 47 66.5 80.5 42 70 ...
     $ ex_rotation : num  110 117 116 118 110 ...
     $ lthorax     : num  61 74.5 51 72 64 60 69 79.5 59 58.5 ...
     $ rthorax     : num  62 76.5 73.5 77 63 64 66 78.5 56 59.5 ...
     $ bw_cmj      : num  36.8 37.2 43 44.7 44.3 ...
     $ w_cmj       : num  29.8 32.6 33.5 35.8 43.7 ...
     $ sprint10    : num  1.79 1.84 1.87 1.77 1.83 ...
     $ sprint30    : num  3.93 4.04 4.17 3.93 4.18 4.17 4.02 4.03 4.06 3.96 ...
     $ velocity    : int  134 141 142 135 138 130 135 136 142 138 ...
     $ hand        : chr  "R" "R" "R" "L" ...

``` r
#summarize pitcher statistics
summary(pitcher)
```

           id            height       int_rotation    ex_rotation   
     Min.   : 11.0   Min.   :170.5   Min.   :25.00   Min.   : 92.5  
     1st Qu.:111.8   1st Qu.:175.9   1st Qu.:45.38   1st Qu.:103.0  
     Median :126.0   Median :178.5   Median :51.00   Median :106.5  
     Mean   :121.6   Mean   :179.7   Mean   :51.71   Mean   :106.8  
     3rd Qu.:142.2   3rd Qu.:183.2   3rd Qu.:57.62   3rd Qu.:113.0  
     Max.   :162.0   Max.   :193.0   Max.   :80.50   Max.   :121.0  
        lthorax         rthorax          bw_cmj          w_cmj      
     Min.   :38.50   Min.   :37.50   Min.   :21.11   Min.   :21.42  
     1st Qu.:57.00   1st Qu.:57.62   1st Qu.:39.53   1st Qu.:32.62  
     Median :62.00   Median :63.00   Median :43.05   Median :35.82  
     Mean   :61.79   Mean   :63.29   Mean   :42.54   Mean   :35.23  
     3rd Qu.:67.50   3rd Qu.:69.00   3rd Qu.:46.11   3rd Qu.:37.77  
     Max.   :79.50   Max.   :78.50   Max.   :52.93   Max.   :47.13  
        sprint10        sprint30        velocity         hand          
     Min.   :1.387   Min.   :3.740   Min.   :130.0   Length:56         
     1st Qu.:1.780   1st Qu.:3.950   1st Qu.:133.0   Class :character  
     Median :1.820   Median :4.030   Median :136.0   Mode  :character  
     Mean   :1.816   Mean   :4.050   Mean   :136.7                     
     3rd Qu.:1.863   3rd Qu.:4.112   3rd Qu.:140.0                     
     Max.   :1.980   Max.   :4.710   Max.   :143.0                     

``` r
#check for missing values to clean up dataset
colSums(is.na(pitcher))
```

              id       height int_rotation  ex_rotation      lthorax      rthorax 
               0            0            0            0            0            0 
          bw_cmj        w_cmj     sprint10     sprint30     velocity         hand 
               0            0            0            0            0            0 

``` r
#create data dictionary
pitcher_dictionary <- dictionary(pitcher)

# metrics of predictors
#| fig-width: 9
#| fig-height: 9
predictor_labels <- c(
  height = "Height",
  int_rotation = "Internal rotation",
  ex_rotation = "External rotation",
  lthorax = "Left thorax rotation",
  rthorax = "Right thorax rotation",
  bw_cmj = "Bodyweight CMJ",
  w_cmj = "Weighted CMJ",
  sprint10 = "10 m sprint",
  sprint30 = "30 m sprint"
)
```

#### Visualizing the Data

``` r
# velocity against all predictors
pitcher |>
  select(velocity, all_of(names(predictor_labels))) |>
  pivot_longer(-velocity, names_to = "predictor", values_to = "value") |>
  ggplot(aes(x = value, y = velocity)) +
  geom_point(alpha = 0.7) +
  facet_wrap(~ predictor, scales = "free_x",
             labeller = as_labeller(predictor_labels)) +
  labs(title = "Velocity against each numeric predictor",
       x = NULL, y = "Velocity (km/h)")
```

![](pitching_velocity_analysis_files/figure-commonmark/unnamed-chunk-3-1.png)

``` r
# distribution of pitching velocity
ggplot(pitcher, aes(x = velocity))+
  geom_histogram(fill = "pink", color = "black", bins = 10)+
  labs(
    title = "Distribution of Pitching Velocity",
    x = "Velocity (mph)",
    y = "Number of Pitchers"
  )
```

![](pitching_velocity_analysis_files/figure-commonmark/unnamed-chunk-3-2.png)

``` r
#initial scatterplot of internal rotation and pitching velocity
ggplot(pitcher, aes(x = int_rotation, y = velocity)) +
  geom_point()+
  labs(
    title = "Internal Rotation across Pitching Velocity",
    x = "Internal Rotation",
    y = "Pitching Velocity"
  )
```

![](pitching_velocity_analysis_files/figure-commonmark/unnamed-chunk-3-3.png)

``` r
# initial scatterplot of external rotation and pitchign velocity
ggplot(pitcher, aes(x = ex_rotation, y = velocity)) +
  geom_point()+
  labs(
    title = "External Rotation across Pitching Velocity",
    x = "External Rotation",
    y = "Pitching Velocity"
  )
```

![](pitching_velocity_analysis_files/figure-commonmark/unnamed-chunk-3-4.png)

``` r
# initial scatterplot of height and pitching velocity
ggplot(pitcher, aes(x = height, y = velocity)) +
  geom_point()+
  labs(
    title = "Height across Pitching Velocity",
    x = "Height",
    y = "Pitching Velocity"
  )
```

![](pitching_velocity_analysis_files/figure-commonmark/unnamed-chunk-3-5.png)

``` r
#countermovement jumps vs. velocity
ggplot(pitcher, aes(x = bw_cmj, y = velocity)) +
  geom_point()+
  labs(
    title = "Bodyweight Countermovement Jump across Pitching Velocity",
    x = "Bodyweight Countermovement Jump",
    y = "Pitching Velocity"
  )
```

![](pitching_velocity_analysis_files/figure-commonmark/unnamed-chunk-3-6.png)

``` r
ggplot(pitcher, aes(x = w_cmj, y = velocity)) +
  geom_point()+
  labs(
    title = "Weighted Countermovement Jump across Pitching Velocity",
    x = "Weighted Countermovement Jump",
    y = "Pitching Velocity"
  )
```

![](pitching_velocity_analysis_files/figure-commonmark/unnamed-chunk-3-7.png)

``` r
#thorax movement vs. velocity
ggplot(pitcher, aes(x = lthorax, y = velocity)) +
  geom_point()+
  labs(
    title = "Left Thorax Movement across Pitching Velocity",
    x = "Left Thorax Movement",
    y = "Pitching Velocity"
  )
```

![](pitching_velocity_analysis_files/figure-commonmark/unnamed-chunk-3-8.png)

``` r
ggplot(pitcher, aes(x = rthorax, y = velocity)) +
  geom_point()+
  labs(
    title = "Right Thorax Movement across Pitching Velocity",
    x = "Right Thorax Movement",
    y = "Pitching Velocity"
  )
```

![](pitching_velocity_analysis_files/figure-commonmark/unnamed-chunk-3-9.png)

``` r
#hand dominance and pitching velocity
ggplot(pitcher,
       aes(x = hand,
           y = velocity)) +
  geom_boxplot(fill = "pink", color =
                  "black", outlier.color =
                  "black")+
                 labs(
                   title = "Distribution of Pitching Velocity\n and Hand Dominance",
                   x = "Throwing Hand",
                   y = "Velocity (mph)"
                 )    
```

![](pitching_velocity_analysis_files/figure-commonmark/unnamed-chunk-3-10.png)

#### Building Statistical Models

##### Baseline: Predict Each Player’s Velocity Using Overall Mean

``` r
# baseline
# calculate mean and assign mean to every row as baseline prediction
mean_velocity <- mean(pitcher$velocity, na.rm = TRUE)
pitcher$pred_velocity <- mean_velocity
# score the baseline
errors <- pitcher$velocity - pitcher$pred_velocity
rmse <- sqrt(mean(errors^2, na.rm = TRUE))
mae <- mean(abs(errors), na.rm = TRUE)
c(baseline_velocity = mean_velocity, RMSE = rmse, MAE = mae)
```

    baseline_velocity              RMSE               MAE 
           136.678571          3.742169          3.262755 

##### Simple Linear Regressions: Test Individual Predictors of Pitching Velocity

###### Summary Table of Simple Linear Regression

``` r
single <- c(names(predictor_labels), "hand")

map_dfr(single, function(p) {
  fit <- lm(reformulate(p, "velocity"), data = pitcher)
  tibble(predictor = p,
         n = nobs(fit),
         r_squared = summary(fit)$r.squared,
         p_value = anova(fit)[["Pr(>F)"]][1])
}) |>
  arrange(desc(r_squared)) |>
  knitr::kable(digits = 3)
```

| predictor    |   n | r_squared | p_value |
|:-------------|----:|----------:|--------:|
| hand         |  56 |     0.092 |   0.023 |
| height       |  56 |     0.062 |   0.063 |
| sprint10     |  56 |     0.061 |   0.067 |
| lthorax      |  56 |     0.037 |   0.155 |
| rthorax      |  56 |     0.026 |   0.235 |
| w_cmj        |  56 |     0.012 |   0.414 |
| bw_cmj       |  56 |     0.004 |   0.629 |
| ex_rotation  |  56 |     0.003 |   0.714 |
| sprint30     |  56 |     0.002 |   0.723 |
| int_rotation |  56 |     0.000 |   0.883 |

###### Height

``` r
height <- lm(velocity ~ height, data = pitcher)
summary(height)
```


    Call:
    lm(formula = velocity ~ height, data = pitcher)

    Residuals:
        Min      1Q  Median      3Q     Max 
    -6.3971 -2.9188 -0.6485  3.2904  6.6863 

    Coefficients:
                 Estimate Std. Error t value Pr(>|t|)    
    (Intercept) 106.70565   15.81801   6.746 1.07e-08 ***
    height        0.16681    0.08799   1.896   0.0633 .  
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Residual standard error: 3.69 on 54 degrees of freedom
    Multiple R-squared:  0.0624,    Adjusted R-squared:  0.04504 
    F-statistic: 3.594 on 1 and 54 DF,  p-value: 0.06335

###### Hand

``` r
hand <- lm(velocity ~ hand, data = pitcher)
summary(hand)
```


    Call:
    lm(formula = velocity ~ hand, data = pitcher)

    Residuals:
        Min      1Q  Median      3Q     Max 
    -7.2727 -2.3295 -0.2727  2.7273  5.7273 

    Coefficients:
                Estimate Std. Error t value Pr(>|t|)    
    (Intercept)  134.500      1.048 128.337   <2e-16 ***
    handR          2.773      1.182   2.345   0.0227 *  
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Residual standard error: 3.63 on 54 degrees of freedom
    Multiple R-squared:  0.09243,   Adjusted R-squared:  0.07563 
    F-statistic:   5.5 on 1 and 54 DF,  p-value: 0.02272

###### Internal Rotation

``` r
int <- lm(velocity ~ int_rotation, data = pitcher)
summary(int)
```


    Call:
    lm(formula = velocity ~ int_rotation, data = pitcher)

    Residuals:
        Min      1Q  Median      3Q     Max 
    -6.7110 -3.6068 -0.6628  3.2933  6.4921 

    Coefficients:
                   Estimate Std. Error t value Pr(>|t|)    
    (Intercept)  137.034551   2.468339  55.517   <2e-16 ***
    int_rotation  -0.006885   0.046712  -0.147    0.883    
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Residual standard error: 3.81 on 54 degrees of freedom
    Multiple R-squared:  0.0004021, Adjusted R-squared:  -0.01811 
    F-statistic: 0.02172 on 1 and 54 DF,  p-value: 0.8834

###### External Rotation

``` r
ex <- lm(velocity ~ ex_rotation, data = pitcher)
summary(ex)
```


    Call:
    lm(formula = velocity ~ ex_rotation, data = pitcher)

    Residuals:
        Min      1Q  Median      3Q     Max 
    -6.7219 -3.3636 -0.5137  3.0821  6.3271 

    Coefficients:
                 Estimate Std. Error t value Pr(>|t|)    
    (Intercept) 139.29407    7.12123  19.560   <2e-16 ***
    ex_rotation  -0.02450    0.06653  -0.368    0.714    
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Residual standard error: 3.806 on 54 degrees of freedom
    Multiple R-squared:  0.002505,  Adjusted R-squared:  -0.01597 
    F-statistic: 0.1356 on 1 and 54 DF,  p-value: 0.7141

###### Left Thorax Rotation

``` r
lorax <- lm(velocity ~ lthorax, data = pitcher)
summary(lorax)
```


    Call:
    lm(formula = velocity ~ lthorax, data = pitcher)

    Residuals:
       Min     1Q Median     3Q    Max 
    -6.530 -2.826 -0.489  3.232  6.345 

    Coefficients:
                 Estimate Std. Error t value Pr(>|t|)    
    (Intercept) 131.55320    3.59133  36.631   <2e-16 ***
    lthorax       0.08295    0.05756   1.441    0.155    
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Residual standard error: 3.74 on 54 degrees of freedom
    Multiple R-squared:  0.03704,   Adjusted R-squared:  0.01921 
    F-statistic: 2.077 on 1 and 54 DF,  p-value: 0.1553

###### Right Thorax Rotation

``` r
rorax <- lm(velocity ~ rthorax, data = pitcher)
summary(rorax)
```


    Call:
    lm(formula = velocity ~ rthorax, data = pitcher)

    Residuals:
        Min      1Q  Median      3Q     Max 
    -6.7263 -2.5932 -0.7608  3.3572  6.7748 

    Coefficients:
                 Estimate Std. Error t value Pr(>|t|)    
    (Intercept) 132.45055    3.55753  37.231   <2e-16 ***
    rthorax       0.06681    0.05565   1.201    0.235    
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Residual standard error: 3.761 on 54 degrees of freedom
    Multiple R-squared:  0.026, Adjusted R-squared:  0.007958 
    F-statistic: 1.441 on 1 and 54 DF,  p-value: 0.2352

###### Body-weight Counter movement Jump

``` r
bw <- lm(velocity ~ bw_cmj, data = pitcher)
summary(bw)
```


    Call:
    lm(formula = velocity ~ bw_cmj, data = pitcher)

    Residuals:
        Min      1Q  Median      3Q     Max 
    -6.9694 -3.3447 -0.6513  3.4338  6.4760 

    Coefficients:
                 Estimate Std. Error t value Pr(>|t|)    
    (Intercept) 138.46609    3.71367  37.285   <2e-16 ***
    bw_cmj       -0.04202    0.08647  -0.486    0.629    
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Residual standard error: 3.803 on 54 degrees of freedom
    Multiple R-squared:  0.004353,  Adjusted R-squared:  -0.01408 
    F-statistic: 0.2361 on 1 and 54 DF,  p-value: 0.629

###### Weighted Counter movement Jump

``` r
w <- lm(velocity ~ w_cmj, data = pitcher)
summary(w)
```


    Call:
    lm(formula = velocity ~ w_cmj, data = pitcher)

    Residuals:
        Min      1Q  Median      3Q     Max 
    -6.7826 -3.2390 -0.6679  3.1689  7.4145 

    Coefficients:
                 Estimate Std. Error t value Pr(>|t|)    
    (Intercept) 133.89064    3.42509  39.091   <2e-16 ***
    w_cmj         0.07912    0.09614   0.823    0.414    
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Residual standard error: 3.787 on 54 degrees of freedom
    Multiple R-squared:  0.01239,   Adjusted R-squared:  -0.005901 
    F-statistic: 0.6773 on 1 and 54 DF,  p-value: 0.4141

###### 10-Meter Sprint

``` r
s10 <- lm(velocity ~ sprint10, data = pitcher)
summary(s10)
```


    Call:
    lm(formula = velocity ~ sprint10, data = pitcher)

    Residuals:
        Min      1Q  Median      3Q     Max 
    -7.4533 -3.0117 -0.5182  3.4136  6.9277 

    Coefficients:
                Estimate Std. Error t value Pr(>|t|)    
    (Intercept)  117.025     10.531  11.112 1.44e-15 ***
    sprint10      10.822      5.793   1.868   0.0672 .  
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Residual standard error: 3.693 on 54 degrees of freedom
    Multiple R-squared:  0.06071,   Adjusted R-squared:  0.04332 
    F-statistic:  3.49 on 1 and 54 DF,  p-value: 0.06716

###### 30-Meter Sprint

``` r
s30 <- lm(velocity ~ sprint30, data = pitcher)
summary(s30)
```


    Call:
    lm(formula = velocity ~ sprint30, data = pitcher)

    Residuals:
       Min     1Q Median     3Q    Max 
    -7.011 -3.073 -0.577  3.259  6.482 

    Coefficients:
                Estimate Std. Error t value Pr(>|t|)    
    (Intercept)  141.024     12.210  11.550 3.26e-16 ***
    sprint30      -1.073      3.012  -0.356    0.723    
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Residual standard error: 3.806 on 54 degrees of freedom
    Multiple R-squared:  0.002344,  Adjusted R-squared:  -0.01613 
    F-statistic: 0.1269 on 1 and 54 DF,  p-value: 0.7231

##### Multiple Linear Regression

###### Hand + Height

``` r
hand_height <- lm(velocity ~ height + hand, data = pitcher)
summary(hand_height)
```


    Call:
    lm(formula = velocity ~ height + hand, data = pitcher)

    Residuals:
        Min      1Q  Median      3Q     Max 
    -6.9858 -2.3351 -0.1673  3.1446  6.0936 

    Coefficients:
                 Estimate Std. Error t value Pr(>|t|)    
    (Intercept) 106.03633   15.21505   6.969 5.06e-09 ***
    height        0.15879    0.08469   1.875   0.0663 .  
    handR         2.68431    1.15667   2.321   0.0242 *  
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Residual standard error: 3.549 on 53 degrees of freedom
    Multiple R-squared:  0.1489,    Adjusted R-squared:  0.1168 
    F-statistic: 4.636 on 2 and 53 DF,  p-value: 0.01395

###### Hand + Height + Sprint10

``` r
hand_height_s10 <- lm(velocity ~ height + hand + sprint10, data = pitcher)
summary(hand_height_s10)
```


    Call:
    lm(formula = velocity ~ height + hand + sprint10, data = pitcher)

    Residuals:
        Min      1Q  Median      3Q     Max 
    -7.4564 -1.9173 -0.6212  2.8666  5.6744 

    Coefficients:
                Estimate Std. Error t value Pr(>|t|)    
    (Intercept) 87.14166   17.59596   4.952 8.13e-06 ***
    height       0.15492    0.08245   1.879   0.0659 .  
    handR        2.71822    1.12588   2.414   0.0193 *  
    sprint10    10.77334    5.41922   1.988   0.0521 .  
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Residual standard error: 3.454 on 52 degrees of freedom
    Multiple R-squared:  0.209, Adjusted R-squared:  0.1634 
    F-statistic:  4.58 on 3 and 52 DF,  p-value: 0.006404

###### Height + Sprint10

``` r
height_s10 <- lm(velocity ~ height + sprint10, data = pitcher)
summary(height_s10)
```


    Call:
    lm(formula = velocity ~ height + sprint10, data = pitcher)

    Residuals:
        Min      1Q  Median      3Q     Max 
    -6.8113 -2.7235 -0.8124  2.9752  6.2105 

    Coefficients:
                Estimate Std. Error t value Pr(>|t|)    
    (Intercept) 88.16690   18.37473   4.798 1.34e-05 ***
    height       0.16310    0.08605   1.895   0.0635 .  
    sprint10    10.57513    5.66006   1.868   0.0672 .  
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Residual standard error: 3.608 on 53 degrees of freedom
    Multiple R-squared:  0.1203,    Adjusted R-squared:  0.08715 
    F-statistic: 3.625 on 2 and 53 DF,  p-value: 0.03345

###### Hand + Sprint10

``` r
hand_s10 <- lm(velocity ~ hand + sprint10, data = pitcher)
summary(hand_s10)
```


    Call:
    lm(formula = velocity ~ hand + sprint10, data = pitcher)

    Residuals:
        Min      1Q  Median      3Q     Max 
    -8.0858 -2.4382 -0.3064  2.8967  6.3373 

    Coefficients:
                Estimate Std. Error t value Pr(>|t|)    
    (Intercept)  114.473     10.135  11.295 1.01e-15 ***
    handR          2.805      1.151   2.436   0.0182 *  
    sprint10      11.014      5.546   1.986   0.0522 .  
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Residual standard error: 3.535 on 53 degrees of freedom
    Multiple R-squared:  0.1553,    Adjusted R-squared:  0.1234 
    F-statistic: 4.872 on 2 and 53 DF,  p-value: 0.01142

###### Body-weight and Weighted Counter movement Jump

``` r
bww <- lm(velocity ~ bw_cmj + w_cmj, data = pitcher)
summary(bww)
```


    Call:
    lm(formula = velocity ~ bw_cmj + w_cmj, data = pitcher)

    Residuals:
        Min      1Q  Median      3Q     Max 
    -6.9822 -2.6583 -0.6059  3.0290  6.7750 

    Coefficients:
                Estimate Std. Error t value Pr(>|t|)    
    (Intercept) 137.0605     3.6388  37.666   <2e-16 ***
    bw_cmj       -0.3130     0.1473  -2.124   0.0383 *  
    w_cmj         0.3670     0.1645   2.232   0.0299 *  
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Residual standard error: 3.67 on 53 degrees of freedom
    Multiple R-squared:  0.08989,   Adjusted R-squared:  0.05555 
    F-statistic: 2.617 on 2 and 53 DF,  p-value: 0.08241

##### AIC Model Selection

``` r
hh <- glm(velocity~height+hand, data = pitcher, family = gaussian)
hhs <- glm(velocity~height+hand+sprint10, data = pitcher, family = gaussian)
heights <- glm(velocity~height+sprint10, data = pitcher, family = gaussian)
hands <- glm(velocity~sprint10+hand, data = pitcher, family = gaussian)
jumps <- glm(velocity~bw_cmj+w_cmj, data = pitcher, family = gaussian)
model_list <- list(hh = hh, hhs = hhs, heights = heights, hands = hands, jumps = jumps)
aic_table <- aictab(cand.set = model_list, sort = TRUE)
print(aic_table)
```


    Model selection based on AICc:

            K   AICc Delta_AICc AICcWt Cum.Wt      LL
    hhs     5 304.79       0.00   0.45   0.45 -146.80
    hands   4 306.06       1.26   0.24   0.70 -148.64
    hh      4 306.48       1.69   0.20   0.89 -148.85
    heights 4 308.33       3.53   0.08   0.97 -149.77
    jumps   4 310.23       5.44   0.03   1.00 -150.72

###### Comparing Mean-Only Baseline

``` r
# keeps velocity and the five predictors used in previous analyses
model_data <- pitcher |>
  select(velocity, height, hand, sprint10, bw_cmj, w_cmj) |>
  drop_na()   # every model must use the same rows

formulas <- list(
  "Mean only"              = velocity ~ 1, #using the mean as the baseline
  "Height"                 = velocity ~ height, #keeps the other combinations of predictors
  "Height + hand"          = velocity ~ height + hand,
  "Height + sprint"        = velocity ~ height + sprint10,
  "Hand + sprint"          = velocity ~ hand + sprint10,
  "Height + hand + sprint" = velocity ~ height + hand + sprint10,
  "Jumps"                  = velocity ~ bw_cmj + w_cmj
)

# leave-one-out cross-validation
# estimate performance on new pitchers without giving up training data to a holdout set
# trains on everyone but one, and every pitcher gets a turn as the test case
loocv_rmse <- function(f, data) {
  errors <- sapply(seq_len(nrow(data)), function(i) {
    fit <- lm(f, data = data[-i, ])
    data$velocity[i] - predict(fit, newdata = data[i, ])
  })
  sqrt(mean(errors^2))
}

results <- tibble(
  model = names(formulas),
  cv_rmse = map_dbl(formulas, loocv_rmse, data = model_data),
  AICc = map_dbl(formulas, \(f) AICc(lm(f, data = model_data)))
) |>
  arrange(cv_rmse)

results
```

    # A tibble: 7 × 3
      model                  cv_rmse  AICc
      <chr>                    <dbl> <dbl>
    1 Height + hand + sprint    3.57  305.
    2 Height + hand             3.61  306.
    3 Hand + sprint             3.64  306.
    4 Height + sprint           3.71  308.
    5 Height                    3.75  310.
    6 Jumps                     3.78  310.
    7 Mean only                 3.81  311.

#### Best Model For Predicting Pitching Velocity

``` r
# best model that has predictors
height_hand_s10 <- results$model[results$model != "Mean only"][1]
final_model <- lm(formulas[[height_hand_s10]], data = model_data)
summary(final_model)
```


    Call:
    lm(formula = formulas[[height_hand_s10]], data = model_data)

    Residuals:
        Min      1Q  Median      3Q     Max 
    -7.4564 -1.9173 -0.6212  2.8666  5.6744 

    Coefficients:
                Estimate Std. Error t value Pr(>|t|)    
    (Intercept) 87.14166   17.59596   4.952 8.13e-06 ***
    height       0.15492    0.08245   1.879   0.0659 .  
    handR        2.71822    1.12588   2.414   0.0193 *  
    sprint10    10.77334    5.41922   1.988   0.0521 .  
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Residual standard error: 3.454 on 52 degrees of freedom
    Multiple R-squared:  0.209, Adjusted R-squared:  0.1634 
    F-statistic:  4.58 on 3 and 52 DF,  p-value: 0.006404

``` r
baseline <- results$cv_rmse[results$model == "Mean only"]
best <- results$cv_rmse[results$model == height_hand_s10]
c(baseline = baseline, best = best,
  pct_improvement = 100 * (baseline - best) / baseline)
```

             baseline.Mean only best.Height + hand + sprint 
                       3.810208                    3.566189 
      pct_improvement.Mean only 
                       6.404344 

The model above explained about 21% of the variation in pitching
velocity among the 56 pitchers in the sample. We see that right-handed
pitchers threw an average of 2.7 km/h faster than their left-handed
counterparts, when height and sprint time are held constant.
Associations with height and 10-meter sprint time were weaker and
statistically uncertain, with the direction of sprint association was
unexpected.

#### Predicted vs. Actual Pitching Velocity

``` r
model_data$cv_pred <- sapply(seq_len(nrow(model_data)), function(i) {
  fit <- lm(formulas[[height_hand_s10]], data = model_data[-i, ])
  predict(fit, newdata = model_data[i, ])
})

ggplot(model_data, aes(x = cv_pred, y = velocity)) +
  geom_point(size = 2.5, alpha = 0.7) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  labs(
    title = "Predicted vs. Actual Pitching Velocity",
    subtitle = paste(height_hand_s10, "model, leave-one-out predictions; dashed line = perfect"),
    x = "Predicted velocity (mph)",
    y = "Actual velocity (mph)"
  ) +
  theme_minimal()
```

![](pitching_velocity_analysis_files/figure-commonmark/unnamed-chunk-24-1.png)

Above is a plot of predicted velocity vs. actual velocity using a model
of height, throwing hand, and 10-meter sprint time performed best under
cross-validation. While it did capture a general trend in pitching
velocity, individual predictions were off by several km/h, meaning that
the model should not be the sole evaluation of pitchers in this study.

#### Diagnostics

``` r
par(mfrow = c(2, 2))
plot(final_model)
```

![](pitching_velocity_analysis_files/figure-commonmark/unnamed-chunk-25-1.png)

``` r
par(mfrow = c(1, 1))
```

We see that the residual diagnostics showed no major violations of
linearity, normality, or constant variance. One observation had high
leverage but did not exceed a Cook’s distance of 0.5.

## Conclusion

Among the numerous models tested, we see that height_hand_s10 had the
lowest cross-validated error of 3.57 km/h compared to the baseline model
of 3.81 km/h for predicting the average pitching velocity, an
improvement of 6.4 points. While the model explains the general trend,
it misses the mark on several individual predictions by multiple km/h.
Therefore, the model shouldn’t be used as the sole evaluation of
pitching velocity.

#### Limitations

While the model does explain a general trend of pitching velocity, the
sample size of 56 pitchers is relatively small, meaning that the results
cannot be widely generalized. However, choosing from several models
allows for the score to be more optimistic in regards to its
predictability. Additionally, these association do not show that a
change in a specific anthropometric measurement would impact a pitcher’s
velocity.
