### db-RDA
library(vegan)
em <- read.csv("", row.names = 1, header = T)
em <- data.frame(t(em))
em <- decostand(em, "hellinger")
env <- read.csv("", row.names = 1, header = T)
names(env)
db_rda <- dbrda(em ~ ., env[,-21], distance = "bray", add = TRUE)

sppscores(db_rda) <- em

db_rda.scaling1 <- summary(db_rda, scaling = 1)
db_rda.scaling1

vif.cca(db_rda)
r2 <- RsquareAdj(db_rda)
db_rda_noadj <- r2$r.squared # 原始 R2
db_rda_adj <- r2$adj.r.squared # 校正后的 R2
envfit <- envfit(db_rda,env,permutations  = 999)
envfit

db_rda.scaling1 <- summary(db_rda, scaling = 1)

db_rda.site <- data.frame(db_rda.scaling1$sites)[1:2]/2
db_rda_sp <- db_rda.scaling1$species[, 1:2]
db_rda.env <- data.frame(db_rda.scaling1$biplot)[1:2]
db_rda.site$name <- rownames(db_rda.site)
db_rda.site$group <- env$Group
db_rda.env$name <- rownames(db_rda.env)

exp_adj <- RsquareAdj(db_rda)$adj.r.squared * db_rda$CCA$eig / sum(db_rda$CCA$eig)
rda1_exp <- paste("RDA1:", round(exp_adj[1] * 100, 2), "%")
rda2_exp <- paste("RDA1:", round(exp_adj[2] * 100, 2), "%")

# ggplot2 作图
library(ggplot2)

p <- ggplot(db_rda.site, aes(dbRDA1, dbRDA2)) +
  geom_point(aes(color = group),size = 4) +
  # stat_ellipse(aes(color = group), level = 0.95, show.legend = FALSE, linetype = 1) +
  theme(panel.grid = element_blank(), panel.background = element_rect(color = "black", fill = "transparent"), legend.title = element_blank(), legend.key = element_rect(fill = "transparent")) +
  labs(x = rda1_exp, y = rda2_exp) +
  geom_vline(xintercept = 0, color = "gray", size = 0.5) +
  geom_hline(yintercept = 0, color = "gray", size = 0.5) +
  geom_segment(data = db_rda.env, aes(x = 0, y = 0, xend = dbRDA1, yend = dbRDA2), arrow = arrow(length = unit(0.2, "cm")), size = 0.6, color = "blue") +
  geom_text(data = db_rda.env, aes(dbRDA1 * 1.1, dbRDA2 * 1.1, label = name), color = "blue", size = 4)

p
topptx(filename = "dbRDA.pptx", width = 7, height = 6)