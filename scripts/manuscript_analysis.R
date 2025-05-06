
# ---- Available Participants And Descriptives ----

# Available IDs
ids = c(basename(optFiles), basename(evalFiles))
ids = gsub("meta_", "", gsub(".csv.RData|.gt3x.RData", "", ids))
ids = gsub("_t1$|HIP$|\\+2", "", ids, ignore.case = T)
ids = as.numeric(gsub("_", ".", ids))

# age and sex
abrains_agesex = foreign::read.spss("H:/My Drive/proyectos/PROFITH/ActiveBrains/Databases/1-pre/DataBase_ActiveBrains_allsample_8Apr20_I.sav", to.data.frame = T)
abrains_agesex = abrains_agesex[, c("ID", "Sex", "Age_I")]
abrains_agesex$Sex = factor(abrains_agesex$Sex, levels = 0:1,
                            labels = c("male", "female"))
abate_agesex = openxlsx::read.xlsx("data/Datos ACTIBATE.xlsx", sheet = 1)
abate_agesex$GED_Sex = factor(abate_agesex$GED_Sex, levels = 1:2,
                              labels = c("male", "female"))
colnames(abrains_agesex) = colnames(abate_agesex) = c("ID", "Sex", "Age")

agesex = rbind(abrains_agesex, abate_agesex)

# keep only participants with acc files
agesex_all = agesex
agesex = agesex[agesex$ID %in% ids,]

save(ids, agesex, file = "results/descriptives.RData")

