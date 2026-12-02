source("../jheem_analyses/applications/SHIELD/shield_specification.R")
# root.dir = "../jheem_analyses/applications/SHIELD/logs/"
# JHEEM.ANALYSES.PATH="../jheem_analyses/applications/SHIELD/logs/"

calib="calib.v2.11.25.s0"
root.dir = get.jheem.root.directory();root.dir

q<-lapply(SHIELD.MSAS.OF.INTEREST,function(x){
get.calibration.progress("shield",x,calib,root.dir = root.dir)
})

q[is.na(q)] 
