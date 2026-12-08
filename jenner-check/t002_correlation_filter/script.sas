data correlation500; set Coeffcorr500;
	if CORRCOEF500 = 1 then delete;
run;
