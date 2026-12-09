

biomass <-  read_excel(  str_c( R.dat.dir , "RAMONA_biomass_TOTAL+JH.xlsx"), sheet = 'Circle_9')


# MODIS NPP DATA
modis <-  read_excel(  str_c( R.dat.dir , "MODIS.NPP.SUMMARY.xlsx") , sheet = 'modis')


modis <- as.data.frame(modis)


modis$date <- as.Date(paste(   modis$year  , modis$doy  ), format = "%Y %j")

modis.dates.all <- as.Date(modis$date) ; modis.date.first <-  as.Date(modis$date[1])  ; modis.date.2nd.last <-  as.Date( modis$date[length(modis$date)-1 ] )  


for (   d in (  1: ( length(modis.dates.all ) - 1 ) )){
  
 # d <- 1
  
  print(paste(d))
  
 # View(modis)
  
  date <- modis.dates.all[d]
  
  npp <- modis[ modis$date == date , 'npp'   ][1]
  year <- modis[ modis$date == date , 'year'   ][1]
  doy <- modis[ modis$date == date , 'doy'   ][1]
  
  date.range <- seq( date , modis.dates.all[ ( 1+ which(modis.dates.all == date )) ] , by = 'day')
  
  
  #date.range <- seq( as.Date("2023-12-30")  , as.Date("2024-01-06" ))
  
  if (  length( unique( year(date.range) )) >  1 ) {  date.range <- date.range[ which( year(date.range) ==  year) ]       }
  
  for (  e in 1: (length(date.range) -1 ) ) { 
    
    # e <- 1
    
    new.row <- nrow(modis) 
    
    modis <- rbind (modis , modis[ nrow(modis), ]  )
    
    
    date <- date.range[e]
    year <- year(date)
    new.doy <- yday(date)
    
    #new.doy <- doy + e
   
    modis[   new.row , 'doy'] <- new.doy 
    modis[   new.row  , 'year'] <-   year 
    modis[   new.row  , 'date'] <-   date #as.Date(paste(   year   ,  new.doy ), format = "%Y %j")
    modis[ new.row , 'npp' ] <- npp
    
  }
  
 # modis[ modis$date %in% date.range, 'npp' ] <- npp
  
}
modis <- modis %>%
  mutate(date = as.Date(date)) %>%
  arrange(date)


modis <- modis %>%
  distinct(date, .keep_all = TRUE)

rownames(modis) <- NULL





#  View(modis)

# 0.0001 converts raw pixel value to kg/m2/8 day period
modis$NPP.osv.kg.ha.d <-  modis$npp * cv.sq.m.2.ha * ( 1 / 8) 
modis$NPP.osv.Mg.ha.d <-  modis$biom.osv.kg.ha.d / 1000
modis$NPP.osv.Mg.ha.yr <- modis$biom.osv.Mg.ha.d * 365


modis$biom.osv.kg.ha.d <-  cv.C.2.biomass * modis$npp * cv.sq.m.2.ha * ( 1 / 8) 
modis$biom.osv.Mg.ha.d <-  modis$biom.osv.kg.ha.d / 1000
modis$biom.osv.Mg.ha.yr <- modis$biom.osv.Mg.ha.d * 365




colnames(biomass)[8] <- 'biom.osv.kg.ha'


biom.osv.unique.months <- unique(biomass$Month)


biomass <- as.data.frame(biomass)
biomass$biom.osv.kg.ha


biomass.period.start <- biom.osv.unique.months[1]
biomass.period.end <-  biom.osv.unique.months[length(biom.osv.unique.months)]
