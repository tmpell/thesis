# Adding year's stats to deer grid
  dg$dvc23 <- Dat2023$dvc_total 
  dg$ehd23 <- Dat2023$ehd_total

# Excluding values outside Indiana Border
  dg$dvc23 <- dg$dvc23*intersections_index
  dg$ehd23 <- dg$ehd23*intersections_index
  
  # Excluding values outside Indiana
  dg$dvc23 <- replace(dg$dvc23,!intersections_index,NA)
  dg$ehd23 <- replace(dg$ehd23,!intersections_index,NA)
  
# Summary Statistics
  summary(dg$dvc23)
  summary(dg$ehd23)

# Histogram
  par(mfrow=c(2,2), pty='s', pch=19)
  hist(dg$dvc23)
  hist(dg$ehd23)

# Corellation coefficients
  p23 <-cor(dg$ehd23, dg$dvc23, method="pearson")
  s23 <-cor(dg$ehd23, dg$dvc23, method="spearman")

# R-Squared value
  lm23 <- lm(dg$ehd23 ~ dg$dvc23)
  sumlm23 <- summary(lm23)
  R3 <- bquote(italic(R)^2 == .(format(sumlm23$r.squared, digits = 4)))

# Plot (unable to generate line of best fit for log-transformed plot)
  plot(dg$ehd23, dg$dvc23)
  abline(lsfit(dg$ehd23, dg$dvc23),col='red')
  legend("topright", bty="n", legend=R3)
  
  plot(log(dg$ehd23), log(dg$dvc23))


# Mapping deer grid EHD and DVC data w/Indiana Border
  DP23 <- ggplot() +
    geom_sf(data = dg, aes(fill=dvc23)) +
    geom_sf(data = Border, fill = "transparent", 
          color = "lightyellow", size = 1)
  EP23 <- ggplot() +
    geom_sf(data = dg, aes(fill=ehd23)) +
    geom_sf(data = Border, fill = "transparent", 
          color = "lightyellow", size = 1)
  
  ggplot() +
    geom_sf(data = dg, aes(fill=dvc23)) +
    geom_sf(data = Border, fill = "transparent", 
            color = "lightyellow", size = 1)
  
  ggplot() +
    geom_sf(data = dg, aes(fill=ehd23)) +
    geom_sf(data = Border, fill = "transparent", 
            color = "lightyellow", size = 1)
  