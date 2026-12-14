# Run after the main pipeline in the same R session.
stopifnot(exists('cce_mg'), exists('csardl_obj'))
options(digits = 16)
audit <- data.frame(Model=c('CCE-MG','CS-ARDL short run'),term='lnGDP',coefficient=c(unname(coef(cce_mg)['lnGDP']),unname(coef(csardl_obj)['lnGDP'])))
stopifnot(all(is.finite(audit$coefficient)))
print(audit)
write.csv(audit, 'GDP_full_precision_audit.csv', row.names=FALSE)
