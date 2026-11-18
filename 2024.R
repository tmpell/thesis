#Adding year's stats to deer grid
      dg$dvc24 <- Dat2024$dvc_total 
      dg$ehd24 <- Dat2024$ehd_total
# Excluding values outside Indiana Border
      dg$dvc24 <- dg$dvc24*intersections_index
      dg$ehd24 <- dg$ehd24*intersections_index
      
# Excluding values outside Indiana
      dg$dvc24 <- replace(dg$dvc24,!intersections_index,NA)
      dg$ehd24 <- replace(dg$ehd24,!intersections_index,NA)
      
# Summary Statistics
  summary(dg$dvc24)
  summary(dg$ehd24)

# Histogram
  par(mfrow=c(2,2), pty='s', pch=19)
  hist(dg$dvc24)
  hist(dg$ehd24)

#Corellation coefficients
  p24 <-cor(dg$ehd24, dg$dvc24, method="pearson")
  s24 <-cor(dg$ehd24, dg$dvc24, method="spearman")
  
# Plots, R-Squared, and Lines of Best fit
# R-Squared value
  lm24 <- lm(dg$ehd24 ~ dg$dvc24)
  sumlm24 <- summary(lm24)
  R4 <- bquote(italic(R)^2 == .(format(sumlm24$r.squared, digits = 4)))

# Plot (unable to generate line of best fit for log-transoformed plot)
  plot(dg$ehd24, dg$dvc24)
  abline(lsfit(dg$ehd24, dg$dvc24),col='red')
  legend("topright", bty="n", legend=R4)
  plot(log(dg$ehd24), log(dg$dvc24))

# Mapping deer grid EHD and DVC data w/Indiana Border
  DP24 <- ggplot() +
    geom_sf(data = dg, aes(fill=dvc24)) +
    geom_sf(data = Border, fill = "transparent", 
          color = "lightyellow", size = 1)
  EP24 <- ggplot() +
    geom_sf(data = dg, aes(fill=ehd24)) +
    geom_sf(data = Border, fill = "transparent", 
          color = "lightyellow", size = 1)
  
  ggplot() +
    geom_sf(data = dg, aes(fill=dvc24)) +
    geom_sf(data = Border, fill = "transparent", 
            color = "lightyellow", size = 1)
  
  ggplot() +
    geom_sf(data = dg, aes(fill=ehd24)) +
    geom_sf(data = Border, fill = "transparent", 
            color = "lightyellow", size = 1)
  