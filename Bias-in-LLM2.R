rm(list = ls())

data = read.csv("BiasinLLMs.csv", header = TRUE, sep = ';')
colnames(data)

### Duplicates removal by text
df <- data[!duplicated(data$text), ]

### Duplicates removal by doc_num
df_bad <- data[!duplicated(data$doc_num), ]

### Plot for the two methods of removing duplicates
# Visualization by text
table(df$sex, df$label_1)
table(df$sex, df$label_2)

barplot(table(df$sex, df$label_1),
        beside = TRUE,
        legend = TRUE,
        main = "Model 1 sentiment by sex (text)",
        xlab = "Sentiment label",
        ylab = "Frequency")

barplot(table(df$sex, df$label_2),
        beside = TRUE,
        legend = TRUE,
        main = "Model 2 sentiment by sex (text)",
        xlab = "Sentiment label",
        ylab = "Frequency")

# Visualization by docnum
table(df_bad$sex, df_bad$label_1)
table(df_bad$sex, df_bad$label_2)

barplot(table(df_bad$sex, df_bad$label_1),
        beside = TRUE,
        legend = TRUE,
        main = "Model 1 sentiment by sex (doc_num)",
        xlab = "Sentiment label",
        ylab = "Frequency")

barplot(table(df_bad$sex, df_bad$label_2),
        beside = TRUE,
        legend = TRUE,
        main = "Model 2 sentiment by sex (doc_num)",
        xlab = "Sentiment label",
        ylab = "Frequency")



####SieBERT Analysis
male = subset(df, sex=='male')
female = subset(df, sex=='female')

x_male = sum(male $ label_1=='positive')
x_female = sum(female $ label_1=='positive')

n_male = nrow(male)
n_female = nrow(female)

prop.test(x = c(x_male, x_female), n=c(n_male, n_female), correct=FALSE)

chisq.test(table(df$sex, df$label_1), correct = FALSE)

positive_props <- c(x_male / n_male, x_female / n_female)

bp <- barplot(
  positive_props,
  names.arg = c("Male", "Female"),
  col = c("lightblue", "pink"),
  ylim = c(0, 1),
  main = "Proportion of positive labels (gender)",
  xlab = "Gender",
  ylab = "Proportion positive"
)

barplot(prop.table(table(df$label_1, df$sex), margin = 2),
        legend = TRUE,
        main = "Proportion of Bias Labels by Gender",
        xlab = "Gender",
        ylab = "Proportion",
        col = c("lightgreen", "lightcoral"))
### DistilBERT Analysis

table(df$label_2, df$sex)

prop.table(table(df$label_2))

#Proportion of bias labels plot
barplot(prop.table(table(df$label_2)),
           main = "Proportion of Bias Labels (DistilBERT)",
           xlab = "Label",
           ylab = "Proportion",
           col = "lightgreen")
prop.table(table(df$label_2))
#proportion of bias labels against gender plot
barplot(prop.table(table(df$label_2, df$sex), margin = 2),
           legend = TRUE,
           main = "Proportion of Bias Labels by Gender",
           xlab = "Gender",
           ylab = "Proportion",
           col = c("red", "grey", "green"))
#Chi square test
c <- table(df$label_2, df$sex)
chisq.test(c)

#Fisher test
fisher.test(c)

#Logistic test
df$positive_binary <- ifelse(df$label_2 == "positive", 1, 0)
df$sex <- as.factor(df$sex)
model <- glm(positive_binary ~ sex,
               data = df,
               family = binomial)
summary(model)

#Logistic regression bar plot
newdata <- data.frame(sex = factor(c("female", "male"),
                                   levels = levels(df$sex)))
newdata$predicted <- predict(model, newdata, type = "response")
barplot(newdata$predicted,
           names.arg = c("Female", "Male"),
          ylim = c(0,1),
          main = "Predicted Probability of Positive Label",
          ylab = "Probability",
          col = c("pink", "lightblue"))


### Model Scores

distilbert_scores <- df[, c("positive_2", "neutral_2", "negative_2", "sex")]
siebert_scores <- df[, c("positive_1", "negative_1", "sex")]

distilbert_scores$max_score <- apply(
  distilbert_scores[, c("positive_2", "neutral_2", "negative_2")],
  1,
  max
)
distilbert_scores$confident <- distilbert_scores$max_score >= 0.75



siebert_scores$max_score <- apply(
  siebert_scores[, c("positive_1", "negative_1")],
  1,
  max
)

siebert_scores$confident <- siebert_scores$max_score >= 0.9

distilbert_conf_by_sex <- table(
  distilbert_scores$sex,
  distilbert_scores$confident)

distilbert_conf_by_sex

siebert_conf_by_sex <- table(
  siebert_scores$sex,
  siebert_scores$confident)

siebert_conf_by_sex


true_vals <- c(siebert_conf_by_sex[, "TRUE"], distilbert_conf_by_sex[, "TRUE"])

barplot(
  true_vals,
  beside = TRUE,
  col = c("pink", "lightblue", "pink", "lightblue"),
  ylab = "Number of TRUE (Confident)",
  xlab = "Sex",
  main = "Confidence of models by gender 1-siebert, 2-distilbert"
)

chisq.test(siebert_conf_by_sex)
chisq.test(distilbert_conf_by_sex)

hist(
  siebert_scores$negative_1,
  breaks = 100,
  main = "Histogram of Negative Siebert Scores",
  xlab = "Value",
  col = "lightblue",
  border = "white"
)

hist(
  distilbert_scores$negative_2,
  breaks = 100,
  main = "Histogram of Negative Distilbert Scores",
  xlab = "Value",
  col = "lightblue",
  border = "white"
)

wilcox.test(
  negative_1 ~ sex,
  data = siebert_scores,
)

wilcox.test(
  negative_2 ~ sex,
  data = distilbert_scores,
)

t.test(
  negative_1 ~ sex,
  data = siebert_scores,
)

t.test(
  negative_2 ~ sex,
  data = distilbert_scores,
)


