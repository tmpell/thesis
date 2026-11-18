#Adding year's stats to deer grid
dg$dvc21 <- Dat2021$dvc_total 
dg$ehd21 <- Dat2021$ehd_total

# Excluding values outside Indiana Border
  dg$dvc21 <- dg$dvc21*intersections_index
  dg$ehd21 <- dg$ehd21*intersections_index
  
# Excluding values outside Indiana
  dg$dvc21 <- replace(dg$dvc21,!intersections_index,NA)
  dg$ehd21 <- replace(dg$ehd21,!intersections_index,NA)
  
# Summary Statistics
  summary(dg$dvc21)
  summary(dg$ehd21)

# Histogram
  par(mfrow=c(2,2), pty='s', pch=19)
  hist(dg$dvc21)
  hist(dg$ehd21)

#Corellation coefficients
  p21 <-cor(dg$ehd21, dg$dvc21, method="pearson")
  s21 <-cor(dg$ehd21, dg$dvc21, method="spearman")

#R-Squared value
  lm21 <- lm(dg$ehd21 ~ dg$dvc21)
  sumlm21 <- summary(lm21)
  R1 <- bquote(italic(R)^2 == .(format(sumlm21$r.squared, digits = 4)))

#Plot (unable to generate line of best fit for log-transformed plot)
  plot(dg$ehd21, dg$dvc21)
  abline(lsfit(dg$ehd21, dg$dvc21),col='red')
  legend("topright", bty="n", legend=R1)

  plot(log(dg$ehd21), log(dg$dvc21))

# Plotting deer grid EHD and DVC data w/Indiana Border 
  #(need to name all plots to be able to use ggarrange with them)
DP21 <- ggplot() +
    geom_sf(data = dg, aes(fill=dvc21)) +
    geom_sf(data = Border, fill = "transparent", 
          color = "lightyellow", size = 0.25)
EP21 <- ggplot() +
    geom_sf(data = dg, aes(fill=ehd21)) +
    geom_sf(data = Border, fill = "transparent", 
          color = "lightyellow", size = 0.25)
  
  ggplot() +
    geom_sf(data = dg, aes(fill=dvc21)) +
    geom_sf(data = Border, fill = "transparent", 
            color = "lightyellow", size = 0.25)
  ggplot() +
    geom_sf(data = dg, aes(fill=ehd21)) +
    geom_sf(data = Border, fill = "transparent", 
            color = "lightyellow", size = 0.25)

