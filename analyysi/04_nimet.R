library(uljas)
f <- "/DATABASE/01 ULKOMAANKAUPPATILASTOT/01 CN/ULJAS_CN2"
n1 <- uljas_class("Classification of Products CN8", f, lang="en")[[1]]
n2 <- uljas_class("Classification of Products CN8", "/DATABASE/01 ULKOMAANKAUPPATILASTOT/01 CN/ULJAS_CN", lang="en")[[1]]
n <- unique(rbind(n2, n1)); n <- n[!duplicated(n$code),]
saveRDS(n, "cn8_nimet.rds"); print(dim(n)); print(head(n[grepl("^8802|^850213", n$code),],20))
