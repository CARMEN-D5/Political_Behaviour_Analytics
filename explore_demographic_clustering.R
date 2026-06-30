# ============================================================
# STEP 1: Preprocessing
# ============================================================
library(tidyverse)
library(rpart)
library(rpart.plot)
library(caret)

df <- read.csv(".\2_IndigenousVoters_2025_CSV_100297_GENERAL.csv")

df_clean <- df %>%
  filter(Q15 != 97) %>%
  mutate(vote_binary = ifelse(Q15 == 2, "Labor", "Non-Labor"))

features_no_leak <- df_clean %>%
  select(Q13,
         Q38_1, Q38_2, Q38_3, Q38_4, Q38_5, Q38_6,
         Q44_1, Q44_2, Q44_3, Q44_4, Q44_5, Q44_6, Q44_7, Q44_8,
         Q40_1, Q40_2, Q40_3, Q40_4, Q40_5,
         Q34_1, Q34_2,
         Q27, Q28, Q29, Q23, Q31,
         vote_binary) %>%
  na.omit()

cat("Sample size:", nrow(features_no_leak), "\n")
cat("#columns:", ncol(features_no_leak), "\n")
cat("column name:", names(features_no_leak), "\n")

# ============================================================
# STEP 2: decision tree - leakage
# ============================================================
features_with_leak <- df_clean %>%
  select(Q13,
         Q38_1, Q38_2, Q38_3, Q38_4, Q38_5, Q38_6,
         Q44_1, Q44_2, Q44_3, Q44_4, Q44_5, Q44_6, Q44_7, Q44_8,
         Q40_1, Q40_2, Q40_3, Q40_4, Q40_5,
         Q34_1, Q34_2,
         Q27, Q28, Q29, Q23, Q31,  # same as no_leak
         Q25_1, Q25_2, Q25_3, Q25_4,  # add leakage variables
         vote_binary) %>%
  na.omit()

tree_leak <- rpart(vote_binary ~ .,
                   data = features_with_leak,
                   method = "class",
                   control = rpart.control(cp=0.01, minsplit=20, maxdepth=5))

cat("\nvariable significance:\n")
print(sort(tree_leak$variable.importance, decreasing=TRUE))

set.seed(42)
train_idx <- createDataPartition(features_with_leak$vote_binary, p=0.8, list=FALSE)
tree_leak_cv <- rpart(vote_binary ~ .,
                      data=features_with_leak[train_idx,], method="class")
preds_leak <- predict(tree_leak_cv, features_with_leak[-train_idx,], type="class")

cat("\nconfusion matrix:\n")
print(confusionMatrix(preds_leak,
                      as.factor(features_with_leak[-train_idx,]$vote_binary)))

rpart.plot(tree_leak, type=4, extra=104,
           main="Decision Tree: Predicting Labor vs. Non-Labor")

png("figure1_tree_leak.png", width=800, height=1000, res=150)
rpart.plot(tree_leak, type=4, extra=104,
           main="Decision Tree: Predicting Labor vs. Non-Labor")
dev.off()
# ============================================================
# STEP 3: decision tree - non-leakage
# ============================================================
set.seed(42)
tree_clean <- rpart(vote_binary ~ .,
                    data = features_no_leak,
                    method = "class",
                    control = rpart.control(cp=0.01,
                                            minsplit=20,
                                            maxdepth=5))

cat("variable significance:\n")
print(sort(tree_clean$variable.importance, decreasing=TRUE))

cat("\nCP table:\n")
printcp(tree_clean)

png("figure2_cp_plot.png", width=800, height=1000, res=150)
plotcp(tree_clean)
dev.off()

# unpruned tree
rpart.plot(tree_clean, type=4, extra=104,
           main="Decision Tree: Leakage Removed (Unpruned)")

png("figure7_unpruned_non-leak_plot.png", width=800, height=1000, res=150)
rpart.plot(tree_clean, type=4, extra=104,
           main="Decision Tree: Leakage Removed (Unpruned)")
dev.off()

# prune
best_cp <- tree_clean$cptable[which.min(tree_clean$cptable[,"xerror"]), "CP"]
cat("\nBest CP:", best_cp, "\n")
tree_pruned <- prune(tree_clean, cp=best_cp)

rpart.plot(tree_pruned, type=4, extra=104,
           main="Decision Tree: Leakage Removed (Pruned)")

cat("\nrules afrer prune:\n")
print(rpart.rules(tree_pruned, cover=TRUE))

png("figure3_tree_pruned.png", width=800, height=1000, res=150)
rpart.plot(tree_pruned, type=4, extra=104,
           main="Decision Tree: Leakage Removed (Pruned)")
dev.off()

# ============================================================
# STEP 4: K-Means clustering
# ============================================================
library(cluster)
library(factoextra)

# use non-leakage variance (remove vote_binary)
cluster_vars <- features_no_leak %>%
  select(-vote_binary)

cluster_scaled <- scale(cluster_vars)

# Choose k
fviz_nbclust(cluster_scaled, kmeans, method = "wss")

png("figure1_elbow.png", width=800, height=1000, res=150)
fviz_nbclust(cluster_scaled, kmeans, method = "wss")
dev.off()

fviz_nbclust(cluster_scaled, kmeans, method="silhouette")


png("figure4_silhouette.png", width=800, height=1000, res=150)
fviz_nbclust(cluster_scaled, kmeans, method="silhouette")
dev.off()

# run K=2, K=3
set.seed(42)
km2 <- kmeans(cluster_scaled, centers=2, nstart=25)
km3 <- kmeans(cluster_scaled, centers=3, nstart=25)

sil2 <- mean(silhouette(km2$cluster, dist(cluster_scaled))[,3])
sil3 <- mean(silhouette(km3$cluster, dist(cluster_scaled))[,3])

cat("K=2 average Silhouette:", round(sil2, 4), "\n")
cat("K=3 average Silhouette:", round(sil3, 4), "\n")

# vote distribution
cat("\nK=2 vote distribution:\n")
print(table(km2$cluster, features_no_leak$vote_binary))

cat("\nK=3 vote distribution:\n")
print(table(km3$cluster, features_no_leak$vote_binary))

# cluster mean 
cat("\nK=2 variable mean:\n")
features_no_leak %>%
  mutate(cluster = as.factor(km2$cluster)) %>%
  group_by(cluster) %>%
  summarise(across(-vote_binary, ~round(mean(.), 2))) %>%
  print(width=Inf)

cat("\nK=3 variable mean:\n")
features_no_leak %>%
  mutate(cluster = as.factor(km3$cluster)) %>%
  group_by(cluster) %>%
  summarise(across(-vote_binary, ~round(mean(.), 2))) %>%
  print(width=Inf)

cluster_means <- features_no_leak %>%
  mutate(cluster = as.factor(km2$cluster)) %>%
  group_by(cluster) %>%
  summarise(across(-vote_binary, mean))

diff <- abs(cluster_means[1,-1] - cluster_means[2,-1])
sort(t(diff)[,1], decreasing=TRUE)

# K=2 visualise
features_no_leak$cluster <- as.factor(km2$cluster)

fviz_cluster(km2, data=cluster_scaled,
             main="Ideological Clusters among First Nations Voters (K=2)")

png("figure5_cluster.png", width=800, height=1000, res=150)
fviz_cluster(km2, data=cluster_scaled,
             main="Ideological Clusters among First Nations Voters (K=2)")

dev.off()
# ============================================================
# STEP 5: Association Rule Mining
# ============================================================
library(arules)
library(arulesViz)

# discritise top 5 significant variables of decision tree
df_rules <- features_no_leak %>%
  mutate(
    # Q27: democratic satisfaction (1=very satisfied, 4=not at all)
    democracy_sat = case_when(
      Q27 <= 2 ~ "Satisfied",
      Q27 >= 3 ~ "Dissatisfied"
    ),
    # Q38_1: agree reduce high tax (1=strongly agree, 5=strongly disagree)
    tax_attitude = case_when(
      Q38_1 <= 2 ~ "AgreeHighTaxBad",
      Q38_1 == 3 ~ "Neutral",
      Q38_1 >= 4 ~ "DisagreeHighTaxBad"
    ),
    # Q28: government trust (1=usually look after themselves最不信任...4=usually trusted)
    govt_trust = case_when(
      Q28 <= 2 ~ "LowTrust",
      Q28 >= 3 ~ "HighTrust"
    ),
    # Q38_3: Big businesses are overpower (1=strongly agree, 5=strongly disagree)
    big_business = case_when(
      Q38_3 <= 2 ~ "AntiBigBusiness",
      Q38_3 == 3 ~ "Neutral",
      Q38_3 >= 4 ~ "ProBigBusiness"
    ),
    # Q34_1: indegenious has equal access to vote (1=strongly agree, 5=strongly disagree)
    voting_equality = case_when(
      Q34_1 <= 2 ~ "AgreeEqualAccess",
      Q34_1 == 3 ~ "Neutral",
      Q34_1 >= 4 ~ "DisagreeEqualAccess"
    ),
    vote_label = vote_binary
  ) %>%
  select(democracy_sat, tax_attitude, govt_trust,
         big_business, voting_equality, vote_label) %>%
  mutate(across(everything(), as.factor))

# check variable distribution
cat("variable distributions:\n")
for(col in names(df_rules)){
  cat("\n", col, ":\n")
  print(table(df_rules[[col]]))
}

trans <- as(df_rules, "transactions")

rules <- apriori(trans,
                 parameter = list(supp=0.1, conf=0.6, minlen=2),
                 appearance = list(rhs="vote_label=Labor"))

rules_sorted <- sort(rules, by="lift")

cat("\nTop 10 rule:\n")
inspect(head(rules_sorted, 10))

cat("\ntotal rules:", length(rules), "\n")

# Visualisation
plot(rules_sorted, method="graph",
     main="Association Rules: Attitudes -> Labor Vote")

png("figure6_rules.png", width=800, height=1000, res=150)
plot(rules_sorted, method="graph",
     main="Association Rules: Attitudes -> Labor Vote")

dev.off()
