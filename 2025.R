# Adding year's stats to deer grid
dg$dvc25 <- Dat2025$dvc_total 
dg$ehd25 <- Dat2025$ehd_total

# Excluding values outside Indiana Border
dg$dvc25 <- dg$dvc25*intersections_index
dg$ehd25 <- dg$ehd25*intersections_index

# Excluding values outside Indiana
dg$dvc25 <- replace(dg$dvc25,!intersections_index,NA)
dg$ehd25 <- replace(dg$ehd25,!intersections_index,NA)

# Summary Statistics
    summary(dg$dvc25)
    summary(dg$ehd25)

# Histogram
    par(mfrow=c(2,2), pty='s', pch=19)
    hist(dg$dvc25)
    hist(dg$ehd25)

# Corellation coefficients
    p25 <-cor(dg$ehd25, dg$dvc25, method="pearson")
    s25 <-cor(dg$ehd25, dg$dvc25, method="spearman")
  
# Plots, R-Squared, and Lines of Best fit
# Creating r-squared value rounded to four sig figs
    lm25 <- lm(dg$ehd25 ~ dg$dvc25)
    sumlm25 <- summary(lm25)
    R5 <- bquote(italic(R)^2 == .(format(sumlm25$r.squared, digits = 4)))

#Plot (unable to generate line of best fit for log-transoformed plot)
    plot(dg$ehd25, dg$dvc25)
    abline(lsfit(dg$ehd25, dg$dvc25),col='red')
    legend("topright", bty="n", legend=R5)
    plot(log(dg$ehd25), log(dg$dvc25))


# Mapping deer grid EHD and DVC data w/Indiana Border
   DP25 <- ggplot() +
      geom_sf(data = dg, aes(fill=dvc25)) +
      geom_sf(data = Border, fill = "transparent", 
          color = "lightyellow", size = 1)
   EP25 <- ggplot() +
      geom_sf(data = dg, aes(fill=ehd25)) +
      geom_sf(data = Border, fill = "transparent", 
          color = "lightyellow", size = 1)
   
   ggplot() +
     geom_sf(data = dg, aes(fill=dvc25)) +
     geom_sf(data = Border, fill = "transparent", 
             color = "lightyellow", size = 1)
   
   ggplot() +
     geom_sf(data = dg, aes(fill=ehd25)) +
     geom_sf(data = Border, fill = "transparent", 
             color = "lightyellow", size = 1)
   