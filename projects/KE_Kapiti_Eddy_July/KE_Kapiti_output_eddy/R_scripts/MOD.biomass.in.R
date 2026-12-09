

# MODIS data
d.all$osv.biomass.Mg.ha.yr.MODIS <- NA
d.all$osv.biomass.Mg.ha.d.MODIS <- NA
d.all$osv.biomass.Mg.ha.yr.MODIS.bc <- NA
d.all$osv.biomass.Mg.ha.d.MODIS.bc <- NA

for (d in 1 : nrow(modis)  ){
  
  # d <- 1
  
  date <- as.Date(modis[d, 'date'])
  
 MOD.NPP.daily <-  modis[modis$date == date , 'NPP.osv.kg.ha.d']
  
  
  
  # Bias correction
  mn.MOD.daily <- mean(modis[, 'NPP.osv.kg.ha.d'] ) 
  MOD.correct.mean <- mn.MOD.daily * MOD.KGE.alpha 
  

  MOD.NPP.daily.bc <-   MOD.NPP.daily #gen.bias.corrct(  MOD.NPP.daily  ,   MOD.correct.mean , mn.MOD.daily  , MOD.KGE.beta  , 1 / MOD.KGE.alpha   )

  
  d.all[  d.all$date == date ,   'osv.NPP.Mg.ha.d.MODIS'] <- MOD.NPP.daily /1000
  d.all[  d.all$date == date ,   'osv.NPP.Mg.ha.yr.MODIS'] <- 365* MOD.NPP.daily/1000
  
  d.all[  d.all$date == date ,   'osv.NPP.Mg.ha.d.MODIS.bc'] <- MOD.NPP.daily.bc /1000
  d.all[  d.all$date == date ,   'osv.NPP.Mg.ha.yr.MODIS.bc'] <- 365*MOD.NPP.daily.bc/1000
  
  # HERBACEOUS aboveground NPP biomass
  d.all[  d.all$date == date ,   'osv.NPP.AG.herb.Mg.ha.d.MODIS'] <- cv.C.2.biomass * frac.NPP.AG * frac.NPP.herb * d.all[  d.all$date == date ,   'osv.NPP.Mg.ha.d.MODIS']
  d.all[  d.all$date == date ,   'osv.NPP.AG.herb.Mg.ha.yr.MODIS'] <-  cv.C.2.biomass * frac.NPP.AG * frac.NPP.herb * d.all[  d.all$date == date ,   'osv.NPP.Mg.ha.yr.MODIS'] 
  
  d.all[  d.all$date == date ,   'osv.NPP.AG.herb.Mg.ha.d.MODIS.bc'] <- cv.C.2.biomass * frac.NPP.AG * frac.NPP.herb * d.all[  d.all$date == date ,   'osv.NPP.Mg.ha.d.MODIS.bc']
  d.all[  d.all$date == date ,   'osv.NPP.AG.herb.Mg.ha.yr.MODIS.bc'] <- cv.C.2.biomass * frac.NPP.AG * frac.NPP.herb *  d.all[  d.all$date == date ,   'osv.NPP.Mg.ha.yr.MODIS.bc'] 
  
  
  
  
  # NPP --> Biomass
  d.all[  d.all$date == date ,   'osv.NPP.Mg.ha.d.MODIS'] <- cv.C.2.biomass * d.all[  d.all$date == date ,   'osv.NPP.Mg.ha.d.MODIS']
  d.all[  d.all$date == date ,   'osv.NPP.Mg.ha.yr.MODIS'] <-  cv.C.2.biomass * d.all[  d.all$date == date ,   'osv.NPP.Mg.ha.yr.MODIS'] 
  
  d.all[  d.all$date == date ,   'osv.NPP.Mg.ha.d.MODIS.bc'] <- cv.C.2.biomass *d.all[  d.all$date == date ,   'osv.NPP.Mg.ha.d.MODIS.bc'] 
  d.all[  d.all$date == date ,   'osv.NPP.Mg.ha.yr.MODIS.bc'] <-  cv.C.2.biomass * d.all[  d.all$date == date ,   'osv.NPP.Mg.ha.yr.MODIS.bc']
  
  
  
  
}

d.all <<-   d.all
