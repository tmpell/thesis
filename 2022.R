#Adding year's stats to deer grid
  dg$dvc22 <- Dat2022$dvc_total 
  dg$ehd22 <- Dat2022$ehd_total

# Excluding values outside Indiana Border
  dg$dvc22 <- dg$dvc22*intersections_index
  dg$ehd22 <- dg$ehd22*intersections_index
  
  # Excluding values outside Indiana
  dg$dvc22 <- replace(dg$dvc22,!intersections_index,NA)
  dg$ehd22 <- replace(dg$ehd22,!intersections_index,NA)
  
# Summary Statistics
  summary(dg$dvc22)
  summary(dg$ehd22)

# Histogram
  par(mfrow=c(2,2), pty='s', pch=19)
  hist(dg$dvc22)
  hist(dg$ehd22)

#Corellation coefficients
  p22 <-cor(dg$ehd22, dg$dvc22, method="pearson")
  s22 <-cor(dg$ehd22, dg$dvc22, method="spearman")

#R-Squared value
  lm22 <- lm(dg$ehd22 ~ dg$dvc22)
  sumlm22 <- summary(lm22)
  R2 <- bquote(italic(R)^2 == .(format(sumlm22$r.squared, digits = 4)))

#Plot (unable to generate line of best fit for log-transoformed plot)
  plot(dg$ehd22, dg$dvc22)
  abline(lsfit(dg$ehd22, dg$dvc22),col='red')
  legend("topright", bty="n", legend=R2)

  plot(log(dg$ehd22), log(dg$dvc22))

# Mapping deer grid EHD and DVC data w/Indiana Border
  DP22 <- ggplot() +
    geom_sf(data = dg, aes(fill=dvc22)) +
    geom_sf(data = Border, fill = "transparent", 
          color = "lightyellow", size = 1)
  EP22 <- ggplot() +
    geom_sf(data = dg, aes(fill=ehd22)) +
    geom_sf(data = Border, fill = "transparent", 
          color = "lightyellow", size = 1)
  
  ggplot() +
    geom_sf(data = dg, aes(fill=dvc22)) +
    geom_sf(data = Border, fill = "transparent", 
            color = "lightyellow", size = 1)
  
  ggplot() +
    geom_sf(data = dg, aes(fill=ehd22)) +
    geom_sf(data = Border, fill = "transparent", 
            color = "lightyellow", size = 1)
  