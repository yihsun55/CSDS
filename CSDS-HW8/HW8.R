# data preparation
install.packages("data.table")
library(data.table)
ac_bundles_dt <- fread("piccollage_accounts_bundles.csv")
ac_bundles_matrix <- as.matrix(ac_bundles_dt[, -1, with=FALSE])

# Question 1(b)-i
cosine_sim <- function(a, b){
  sum(a*b) / (sqrt(sum(a^2))*sqrt(sum(b^2)))
}
cosine_recos <- function(items_matrix, item_name) {
  # extract column vector for item_name from matrix
  item_vector <- items_matrix[ ,item_name]
  # apply cosine_sim on all columns versus item_vector
  sims <- apply(items_matrix, 2, function(x) cosine_sim(item_vector, x))
  # sort cosine similarity values
  sort_sims <- sort(sims, decreasing = TRUE) 
  # names of the top six similar items including item_vector itself
  top_names <- names(head(sort_sims)) 
  return(top_names)
}
cosine_recos(ac_bundles_matrix, "betweenspring")

# Question 1(b)-ii
ctr_ac_bundles_matrix <- apply(ac_bundles_matrix, 2, function(x) x - mean(x))
cosine_recos(ctr_ac_bundles_matrix, "betweenspring")

# Question 1(b)-iii
adj_ac_bundles_matrix <- t(apply(ac_bundles_matrix, 1, function(x) x - mean(x)))
cosine_recos(adj_ac_bundles_matrix, "betweenspring")

# Question 1(d)
embed_vec <- readRDS("description_embeddings.rds")
cosine_recos(embed_vec, "Little Women")

# Question 2(a)~(f)
library(compstatslib)
interactive_regression()

# Question 2(g)
pts <- interactive_regression()
summary( lm( pts$y ~ pts$x ))
cor(pts$x, pts$y)
pts_std <- scale(pts)
summary( lm( pts_std[,"y"] ~ pts_std[,"x"] ))
cor(pts_std[,"x"], pts_std[,"y"])