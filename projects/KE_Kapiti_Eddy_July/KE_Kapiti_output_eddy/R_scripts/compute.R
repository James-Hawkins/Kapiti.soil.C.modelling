# Computation
{
  
  # FLUX TOWER
  
  d.all$gpp.osv.kg.ha <-  d.all$gpp.osv * cv.sq.m.2.ha * cv.microml.2.kg * cv.mml.c.2.co2  * cv.sec.2.d 
  
  
  d.all$reco.osv.kg.ha <-  d.all$reco.osv * cv.sq.m.2.ha * cv.microml.2.kg * cv.mml.c.2.co2  * cv.sec.2.d 
  
  
  # convert observed eddy in mm per sq m per s to kg per ha
  #d.all$NEE.obs.kg.ha <- d.all$nee.osv * cv.sq.m.2.ha * cv.microml.2.kg * cv.mml.c.2.co2  * cv.sec.2.d 
  
  # new method
  d.all$NEE.obs.kg.ha <-  (1) *d.all$reco.osv.kg.ha - d.all$gpp.osv.kg.ha   #d.all$nee.osv * cv.sq.m.2.ha * cv.microml.2.kg * cv.mml.c.2.co2  * cv.sec.2.d 
  
  
  
  d.all[   is.na(d.all$NEE.obs.kg.ha) , 'NEE.obs.kg.ha'] <- NA
  #d.all[d.all$NEE.obs.kg.ha < -90 & !is.na(d.all$NEE.obs.kg.ha) , 'NEE.obs.kg.ha'] <- NA
  
  
  d.all$ET.osv <- d.all$ET.osv
  
  #  - - - LANDSCAPEDNDC
  

  if (  cm.gpp.1  ) {
    
  d.all$GPP.sim <- cv.sq.m.2.ha * ( d.all$co2.upt )
  

  }
  
  if (  cm.gpp.2 ) {
  # C balance method
  d.all$NPP.mod <-  cv.sq.m.2.ha *  (
    d.all$fol.grow
    + d.all$fru.grow
    + d.all$fn.rt.grow 
    + d.all$lst.grow 
    + d.all$fac.grow
  ) 
  
  d.all$R.a.mod <-  cv.sq.m.2.ha *  (
    d.all$fol.resp 
    + d.all$frt.resp 
    + d.all$fn.rt.resp 
    + d.all$lst.resp) #+ d.all$emis.auto
  
  
   d.all$GPP.sim <-   d.all$NPP.mod +   d.all$R.a.mod 
  }
 
  # Reco
  if (  cm.ter.1 ) {
  d.all$TER.sim <- cv.sq.m.2.ha *  (d.all$maint.resp + d.all$transp.resp + d.all$growth.resp) + d.all$emis.hetero
  }
  
  if (  cm.ter.2) {
  d.all$TER.sim <- cv.sq.m.2.ha *  (d.all$fol.resp + d.all$frt.resp + d.all$fn.rt.resp + d.all$lst.resp) + d.all$emis.hetero
  }
  

  
  d.all$NEE.mod <-   (1) * d.all$TER.sim - d.all$GPP.sim 
  
  
  d.all$NPP.sim.MOD.eq <- d.all$GPP.sim -  (
    d.all$maint.resp
#    + d.all$growth.resp 
   # + d.all$transp.resp
    ) * cv.sq.m.2.ha
  

  d.all$NPP.sim.2 <-  cv.sq.m.2.ha *  (
    d.all$fol.grow
    + d.all$fru.grow
    + d.all$fn.rt.grow 
    + d.all$lst.grow 
    + d.all$fac.grow
  ) 
  
  d.all$NPP.sim.DM <-  d.all$NPP.sim 
  d.all$NPP.sim.2.DM <-  d.all$NPP.sim 
  
  
  d.all$et.sim <- d.all$et.sim.mm
  
  

  # HERBACEOUS NPP ONLY
  d.all$NPP.herb.AG.sim <- frac.NPP.AG *  ( d.all$co2.upt.herb -  d.all$maint.resp.herb - d.all$growth.resp.herb - d.all$transp.resp.herb) * cv.sq.m.2.ha
  
  d.all$BIOM.herb.AG.sim <-  cv.C.2.biomass *  frac.NPP.AG * ( d.all$co2.upt.herb -  d.all$maint.resp.herb - d.all$growth.resp.herb - d.all$transp.resp.herb) * cv.sq.m.2.ha
  
  
}

d.all <<- d.all


