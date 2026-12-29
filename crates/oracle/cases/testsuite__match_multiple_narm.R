# From GNU R's own test scripts: match multiple narm.
for(f in list(sum,prod,max,min,range,any,all)) print(tryCatch(f(1,na.rm=TRUE,na.rm=FALSE), error=conditionMessage))
