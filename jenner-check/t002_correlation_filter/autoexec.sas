/* cap input rows for the captured run */
options obs=100;

/* small stand-in for the Coeffcorr500 table that sp500_script.sas builds with PROC IML */
data Coeffcorr500;
	do k=1 to 40;
		CORRCOEF500 = ifn(mod(k,5)=0, 1, 0.1*mod(k,7) - 0.2);
		output;
	end;
	drop k;
run;
