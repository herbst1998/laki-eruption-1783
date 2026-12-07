# Laki eruption 1783: all 11 poster figures
library(ncdf4)
library(maps)

data_dir <- Sys.getenv("LAKI_DATA_DIR", "data")
output_dir <- Sys.getenv("LAKI_OUTPUT_DIR", "results")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# Resolve original and renamed NetCDF files without hard-coded OS paths.
find_nc <- function(var) {
  hits <- list.files(data_dir, pattern = paste0("ensmean_", var, "_abs"), full.names = TRUE)
  hits <- hits[!dir.exists(hits)]
  if (length(hits) != 1L) stop("Expected exactly one input for ", var, "; found ", length(hits))
  hits
}

ref <- 1753:1782
xlim <- c(-80, 50)
ylim <- c(25, 80)

# Export identical drawing commands to high-resolution PNG and vector PDF.
export_plot <- function(name, width, height, draw) {
  for (ext in c("png", "pdf")) {
    path <- file.path(output_dir, paste0(name, ".", ext))
    if (ext == "png") png(path, width=width, height=height, units="in", res=300, bg="white", pointsize=12)
    else pdf(path, width=width, height=height, family="Helvetica", pointsize=12, useDingbats=FALSE)
    tryCatch(draw(), finally=dev.off())
  }
}
ink <- "#19354B"
blue <- "#2166AC"
red <- "#B2182B"
shade <- "#E8EFF4"
# 1. ModE-RA seasonal anomaly maps

make_maps <- function(file, var, label, unit, factor, colours) {
  nc <- nc_open(find_nc(var))
  on.exit(nc_close(nc))
  lon <- ncvar_get(nc, "longitude")
  lat <- ncvar_get(nc, "latitude")
  time <- ncvar_get(nc, "time")
  
  stopifnot(all(time == 0:7055),
            nc$dim$time$units == "months since 1421-01-15 00:00:00",
            identical(sapply(nc$var[[var]]$dim, function(d) d$name),
                      c("longitude", "latitude", "time")))
  
  year <- 1421 + time %/% 12
  month <- time %% 12 + 1
  
  # Include December 1752 for DJF 1753
  t <- which(year >= 1752 & year <= 1784)
  x <- ncvar_get(nc, var, start = c(1, 1, min(t)),
                 count = c(-1, -1, length(t))) * factor
  
  year <- year[t]
  month <- month[t]
  i <- which(lon >= xlim[1] & lon <= xlim[2])
  j <- which(lat >= ylim[1] & lat <= ylim[2])
  i <- i[order(lon[i])]
  j <- j[order(lat[j])]
  x <- x[i, j, , drop = FALSE]
  lon <- lon[i]
  lat <- lat[j]
  
  summer <- month %in% 6:8
  winter <- month %in% c(12, 1, 2)
  winter_year <- year + (month == 12)
  
  avg <- function(sel, n) {
    stopifnot(sum(sel) == n)
    apply(x[, , sel, drop = FALSE], c(1, 2), mean)
  }
  
  ref_jja <- avg(summer & year %in% ref, 90)
  ref_djf <- avg(winter & winter_year %in% ref, 90)
  
  a <- list(avg(summer & year == 1783, 3) - ref_jja,
            avg(winter & winter_year == 1784, 3) - ref_djf,
            avg(summer & year == 1784, 3) - ref_jja)
  
  seasons <- c("JJA 1783", "DJF 1783/84", "JJA 1784")
  names <- c("JJA_1783", "DJF_1783-84", "JJA_1784")
  
  lim <- max(abs(unlist(a)), na.rm = TRUE)
  stopifnot(is.finite(lim), lim > 0)
  lim <- ceiling(lim * 10) / 10
  levels <- seq(-lim, lim, length.out = 22)
  cols <- colorRampPalette(colours)(21)
  
  for (k in 1:3) {
    export_plot(paste0(var, "_", names[k]), 8, 5.8, function() {
      par(mar=c(3.5,3.5,2.8,1), family="sans", col.axis=ink, col.lab=ink)
      filled.contour(lon, lat, a[[k]], levels=levels, col=cols,
        xlim=xlim, ylim=ylim,
        plot.title=title(main=paste(label, "|", seasons[k]), col.main=ink,
                         xlab="Longitude", ylab="Latitude"),
        key.title=title(main=unit, cex.main=.85),
        plot.axes={
          axis(1, at=seq(-80,40,20)); axis(2, at=seq(30,80,10), las=1)
          maps::map("world", add=TRUE, lwd=.7, col="#333333")
          if(var=="temp2") rect(5,45,20,55,border="#111111",lwd=1.8,lty=2)
        })
    })
  }
}

# Temperature, sea level pressure and precipitation

make_maps("ModE-RA_ensmean_temp2_abs_1420-2009.nc.sec", "temp2",
          "Temperature", "\u00b0C", 1, c("#2166AC", "white", "#B2182B"))

make_maps("ModE-RA_ensmean_slp_abs_1420-2009nc.sec", "slp",
          "Sea level pressure", "hPa", 1/100, c("#2166AC", "white", "#B2182B"))

make_maps("ModE-RA_ensmean_totprec_abs_1420-2009nc.sec", "totprec",
          "Precipitation", "mm/day", 86400, c("#8C510A", "white", "#01665E"))


# 2. Annual volcanic and solar forcing time series

forcing <- read.table(file.path(data_dir, "exercise3_predictors.txt"), header = TRUE)
forcing <- subset(forcing, YR >= 1750 & YR <= 1820)
stopifnot(all(forcing$YR == 1750:1820), nrow(forcing) == 71)

make_series <- function(values, name, label, unit, colour) {
  export_plot(paste0(name, "_1750-1820"), 8, 4, function() {
  
  par(mar = c(4.5, 7, 4, 1.5), family = "sans", las = 1)
  
  yrange <- range(values, na.rm = TRUE)
  span <- diff(yrange)
  
  plot(forcing$YR, values, type = "n", xlab = "Year", ylab = "",
       ylim = c(yrange[1] - 0.04 * span, yrange[2] + 0.22 * span),
       main = label, cex.main = 1.25)
  
  mtext(unit, side = 2, line = 5, las = 0)
  
  u <- par("usr")
  rect(1782.5, u[3], 1784.5, u[4], col = "#F5D9D5", border = NA)
  abline(h = axTicks(2), col = "grey90", lwd = 0.6)
  lines(forcing$YR, values, col = colour, lwd = 2)
  abline(v = 1783, col = "#B2182B", lty = 2)
  
  text(1785, yrange[2] + 0.12 * span, "Laki 1783-84", pos = 4,
       col = "#B2182B", cex = 0.85)
  
  box()
  })
}

make_series(forcing$VOLC.AOD., "VOLC", "Volcanic aerosol optical depth (VOLC)",
            "AOD (dimensionless)", "#374151")

make_series(forcing$TSI.W.m2., "TSI", "Total solar irradiance (TSI)",
            expression(W/m^2), "#B7791F")

cat("Figures saved in:", output_dir, "\n")
print(list.files(output_dir, pattern = "\\.png$"))
# 3. Regional and hemispheric temperature series.
# Equal-month seasonal means match the original maps.
# DJF is labelled by January/February year; December belongs to the previous year.
regional_series <- function(bounds) {
  nc <- nc_open(find_nc("temp2"))
  on.exit(nc_close(nc))
  lon <- ncvar_get(nc, "longitude")
  lat <- ncvar_get(nc, "latitude")
  time <- ncvar_get(nc, "time")
  stopifnot(all(time == 0:7055),
            nc$dim$time$units == "months since 1421-01-15 00:00:00",
            identical(sapply(nc$var$temp2$dim, function(d) d$name),
                      c("longitude", "latitude", "time")))
  year <- 1421 + time %/% 12
  month <- time %% 12 + 1
  t <- which(year >= 1732 & year <= 1790)
  i <- which(lon >= bounds[1] & lon <= bounds[2])
  j <- which(lat >= bounds[3] & lat <= bounds[4])
  w <- matrix(rep(cos(lat[j]*pi/180), each=length(i)), nrow=length(i))
  # Read one month at a time to keep memory use low.
  v <- vapply(t, function(k) {
    a <- ncvar_get(nc, "temp2", start=c(1,1,k), count=c(-1,-1,1))[i,j,drop=FALSE]
    stopifnot(all(is.finite(a)))
    sum(a*w)/sum(w)
  }, numeric(1))
  d <- data.frame(year=year[t], month=month[t], temperature=v)
  d$anomaly <- d$temperature - vapply(d$month, function(m)
    mean(d$temperature[d$year %in% ref & d$month==m]), numeric(1))
  d
}
ce <- regional_series(c(5,20,45,55))
nh <- regional_series(c(-Inf,Inf,0,90))
seasonal <- function(d, season) {
  months <- if (season=="JJA") 6:8 else c(12,1,2)
  d <- d[d$month %in% months,]
  y <- d$year + (season=="DJF" & d$month==12)
  vals <- vapply(1733:1790, function(k) {
    x <- d$temperature[y==k]; stopifnot(length(x)==3); mean(x)
  }, numeric(1))
  data.frame(year=1733:1790, season=season, temperature=vals)
}
seas <- rbind(seasonal(ce,"JJA"), seasonal(ce,"DJF"))
seas$anomaly <- seas$temperature - vapply(seas$season, function(k)
  mean(seas$temperature[seas$season==k & seas$year %in% ref]), numeric(1))
events <- data.frame(season=c("JJA","DJF","JJA"), year=c(1783,1784,1784),
                     event=c("JJA 1783","DJF 1783/84","JJA 1784"))
stats <- do.call(rbind,lapply(c(20,30,50), function(n) {
  do.call(rbind,lapply(seq_len(nrow(events)), function(i) {
    e <- events[i,]; d <- seas[seas$season==e$season,]
    b <- d$temperature[d$year %in% (1783-n):1782]
    v <- d$temperature[d$year==e$year]
    stopifnot(length(b)==n, length(v)==1, sd(b)>0)
    data.frame(event=e$event, baseline_years=n, anomaly=v-mean(b),
               reference_sd=sd(b), z=(v-mean(b))/sd(b),
               colder=sum(b<v), ties=sum(b==v), rank_coldest=1+sum(b<v))
  }))
}))
write.csv(stats,file.path(output_dir,"CE_baseline_sensitivity.csv"),row.names=FALSE)
write.csv(seas,file.path(output_dir,"CE_seasonal.csv"),row.names=FALSE)
write.csv(ce,file.path(output_dir,"CE_monthly.csv"),row.names=FALSE)
write.csv(nh,file.path(output_dir,"NH_monthly.csv"),row.names=FALSE)
# Poster time series: reference shading and event labels.
export_plot("CE_seasonal", 8, 6, function() {
  par(mfrow=c(2,1), mar=c(3.2,4.4,2.3,1), family="sans", las=1)
  for (k in c("JJA","DJF")) {
    d <- subset(seas,season==k & year>=1753)
    sdref <- sd(d$temperature[d$year %in% ref])
    yr <- range(d$anomaly,c(-2,2)*sdref)
    yr <- yr + c(-.12,.16)*diff(yr)
    plot(d$year,d$anomaly,type="n",xlab=if(k=="DJF") "Season year (DJF: Jan/Feb year)" else "",
         ylab="Anomaly (deg C)", main=paste("Central Europe |",k), ylim=yr, col.main=ink)
    u <- par("usr")
    rect(1752.5,u[3],1782.5,u[4],col=shade,border=NA)
    abline(h=0,col="grey55")
    abline(h=c(-2,2)*sdref,lty=2,col="grey45")
    text(1754,c(-2,2)*sdref,c("-2 SD","+2 SD"),pos=3,cex=.75)
    lines(d$year,d$anomaly,col=ink,lwd=1.5)
    points(d$year,d$anomaly,pch=16,cex=.55,col=ink)
    e <- events[events$season==k,]
    v <- d$anomaly[match(e$year,d$year)]
    points(e$year,v,pch=19,col=ifelse(v>0,red,blue),cex=1.4)
    text(e$year,v,e$event,pos=ifelse(k=="DJF",4,c(2,4)),cex=.75)
    if(k=="JJA") legend("topleft","1753-1782 reference",fill=shade,border=NA,bty="n",cex=.75)
    box()
  }
})

# Annual AOD is shown as discrete annual values, not monthly interpolation.
export_plot("Forcing_temperature_combined", 8, 7, function() {
  par(mfrow=c(3,1),mar=c(2.1,4.5,2.1,1),family="sans",las=1)
  limits <- as.Date(c("1782-01-01","1786-01-01"))
  ticks <- as.Date(paste0(1782:1786,"-01-01"))
  start <- as.Date("1783-06-08"); end <- as.Date("1784-02-07")
  f <- subset(forcing,YR>=1782 & YR<=1785)
  dates <- as.Date(paste0(f$YR,"-07-01"))
  plot(dates,f$VOLC.AOD.,type="n",xlim=limits,ylim=c(0,max(f$VOLC.AOD.)*1.15),
       xaxt="n",xlab="",ylab="AOD",main="(a) Annual volcanic aerosol optical depth",col.main=ink)
  u <- par("usr"); rect(start,u[3],end,u[4],col=shade,border=NA)
  segments(dates,0,dates,f$VOLC.AOD.,lwd=3,col=ink)
  points(dates,f$VOLC.AOD.,pch=19,col=ink)
  axis(1,at=ticks,labels=FALSE); box()
  legend("topright","Eruption period",fill=shade,border=NA,bty="n",cex=.75)
  for(region in c("Northern Hemisphere","Central Europe")) {
    d <- if(region=="Central Europe") ce else nh
    d <- subset(d,year>=1782 & year<=1785)
    date <- as.Date(sprintf("%04d-%02d-15",d$year,d$month))
    plot(date,d$anomaly,type="n",xlim=limits,xaxt="n",xlab="",ylab="Anomaly (deg C)",
         main=paste(if(region=="Central Europe") "(c)" else "(b)",region),col.main=ink)
    u <- par("usr"); rect(start,u[3],end,u[4],col=shade,border=NA)
    abline(h=0,col="grey55")
    lines(date,d$anomaly,col=ink,lwd=2)
    points(date,d$anomaly,pch=16,cex=.5,col=ifelse(d$anomaly>0,red,blue))
    axis(1,at=ticks,labels=if(region=="Central Europe") 1782:1786 else FALSE)
    box()
  }
})
export_plot("CE_sensitivity",8,4.8,function() {
  par(mar=c(4,4.5,3,1),las=1)
  m <- sapply(c(20,30,50),function(n) stats$anomaly[stats$baseline_years==n])
  b <- barplot(t(m),beside=TRUE,names.arg=events$event,col=c("#AAB9C6",blue,ink),
       ylim=c(-4.1,1.3),ylab="Temperature anomaly (deg C)",main="Reference-period sensitivity")
  text(b,t(m),sprintf("%.2f",t(m)),pos=ifelse(t(m)>0,3,1),cex=.75)
  legend("bottomleft",c("1763-1782","1753-1782","1733-1782"),
         fill=c("#AAB9C6",blue,ink),bty="n",cex=.8)
  abline(h=0)
})
export_plot("CE_region",6,4.5,function() {
  maps::map("world",xlim=c(-10,35),ylim=c(35,65),fill=TRUE,col="grey90")
  rect(5,45,20,55,border=red,lwd=2)
  axis(1); axis(2); box(); title("Central European study region")
})
print(stats)
cat("Poster PNG, PDF and CSV outputs:", normalizePath(output_dir), "\\n")
