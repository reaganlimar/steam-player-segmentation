# install.packages(c("data.table", "ggplot2"))

library(data.table)
library(ggplot2)
library(cluster)
set.seed(1)

# Load data & checks
df <- fread("steam-data/reviews_small.csv", encoding = "UTF-8")

dim(df)
str(df)
colSums(is.na(df))
range(df$date, na.rm = TRUE)

# Clean
n_raw <- nrow(df)
df <- unique(df)
n_unique <- nrow(df)
df <- df[!is.na(username) & username != ""]
n_named <- nrow(df)
df <- df[!is.na(hours) & hours >= 0]
n_clean <- nrow(df)

data.table(step    = c("duplicates", "no username", 
                       "missing or negative hours"),
           removed = c(n_raw - n_unique, 
                       n_unique - n_named, 
                       n_named - n_clean))

# Separate one row per reviewer
reviewers <- df[, .(
  review_count = .N, 
  median_hours = as.numeric(median(hours, na.rm = TRUE)),
  products = as.numeric(median(products, na.rm = TRUE)),
  review_length = as.numeric(median(text_length)),
  early_share = mean(early_access)
  ), by = username]

table(pmin(reviewers$review_count, 10))
reviewers <- na.omit(reviewers[review_count >= 5])
nrow(reviewers)

num <- c("review_count", "median_hours", "products", 
         "review_length", "early_share")

# Check outliers
sapply(reviewers[, ..num], quantile, 
       probs = c(0, 0.5, 0.95, 0.99, 0.999, 1))

long <- melt(reviewers, id.vars = "username", measure.vars = num)

p_box <- ggplot(long, aes(x = "", y = log1p(value))) +
  geom_boxplot() +
  facet_wrap(~ variable, scales = "free") +
  labs(title = "Outlier check (log scale)", x = NULL, y = "log(1 + value)")
print(p_box)
ggsave("screenshots/fig_outliers.png", p_box, width = 9, height = 6)

# Explore
p_hist <- ggplot(long, aes(log1p(value))) +
  geom_histogram(bins = 40) +
  facet_wrap(~ variable, scales = "free") +
  labs(title = "Reviewer features (log scale)", x = "log(1 + value)", y = "Reviewers")
print(p_hist)
ggsave("screenshots/fig1_distributions.png", p_hist, width = 9, height = 6)

# Correlation
corr <- as.data.frame(as.table(cor(reviewers[, ..num], method = "spearman")))
p_corr <- ggplot(corr, aes(Var1, Var2, fill = Freq)) +
  geom_tile() +
  geom_text(aes(label = round(Freq, 2))) +
  scale_fill_gradient2(limits = c(-1, 1)) +
  labs(title = "Spearman correlation", x = NULL, y = NULL, fill = "r") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
print(p_corr)
ggsave("screenshots/fig2_correlation.png", p_corr, width = 7, height = 6)

# Cap, transform, scale
x <- as.data.frame(reviewers[, ..num])
for (v in setdiff(num, "early_share")) {
  x[[v]] <- pmin(x[[v]], quantile(x[[v]], 0.99))
  x[[v]] <- log1p(x[[v]])
}
x <- scale(x)
summary(x)

# Clusters
ks <- 2:8
idx <- sample(nrow(x), 5000)
d <- dist(x[idx, ])

scores <- rbindlist(lapply(ks, function(k) {
  km <- kmeans(x, centers = k, nstart = 10, iter.max = 100, algorithm = "MacQueen")
  sil <- silhouette(km$cluster[idx], d)
  data.table(k = k, within_ss = km$tot.withinss, silhouette = mean(sil[, 3]))
}))
scores

p_k <- ggplot(melt(scores, id.vars = "k"), aes(k, value)) +
  geom_line() + geom_point() +
  facet_wrap(~ variable, scales = "free_y") +
  labs(title = "Choosing k", y = NULL)
print(p_k)
ggsave("screenshots/fig3_choose_k.png", p_k, width = 9, height = 4)

# Clustering
k <- 5
km <- kmeans(x, centers = k, nstart = 25, iter.max = 100, algorithm = "MacQueen")
reviewers[, segment := factor(km$cluster)]

# Name segments by feature
cent <- as.data.table(km$centers)
labels <- character(k)
pick <- function(col) {
  free <- which(labels == "")
  free[which.max(cent[[col]][free])]
}
labels[pick("early_share")]   <- "Early Access Explorers"
labels[pick("review_count")]  <- "Prolific Reviewers"
labels[pick("median_hours")]  <- "Deep Players"
labels[pick("review_length")] <- "Collector-Writers"
labels[labels == ""]          <- "Casual Brief Reviewers"

data.table(segment = 1:k, name = labels)
reviewers[, segment_name := factor(labels[as.integer(segment)], levels = labels)]

# Segments 2D
pca <- prcomp(x)
summary(pca)
pts <- data.table(pca$x[idx, 1:2], segment = reviewers$segment_name[idx])
p_pca <- ggplot(pts, aes(PC1, PC2, color = segment)) +
  geom_point(alpha = 0.4, size = 1) +
  labs(title = "Segments on the first two principal components")
print(p_pca)
ggsave("screenshots/fig4_segments_pca.png", p_pca, width = 8, height = 6)

# Segment profiles
profile <- reviewers[, c(.(reviewers = .N, share = .N / nrow(reviewers)),
                         lapply(.SD, function(v) as.numeric(median(v)))),
                     by = segment_name, .SDcols = num][order(segment_name)]
profile
reviewers[, .(mean_early_share = mean(early_share)), by = segment_name][order(segment_name)]

centers <- data.table(segment = factor(labels, levels = labels), km$centers)
p_prof <- ggplot(melt(centers, id.vars = "segment"), aes(variable, value, fill = segment)) +
  geom_col(position = "dodge") +
  labs(title = "Segment profiles", x = NULL, y = "Standard deviations from average") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
print(p_prof)
ggsave("screenshots/fig5_profiles.png", p_prof, width = 9, height = 5)
