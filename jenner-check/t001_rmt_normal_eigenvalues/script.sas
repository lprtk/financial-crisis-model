/** Normal multivariate law **/
proc iml;

	free lambda;
	do rep=1 to 5000;
		N=15;
		wind=6*22;
		Mean=j(1,N,0);
		R=j(wind,N,0);
		call randgen(R, 'NORMAL', 0.5, 1);
		Cov=cov(R);
		call randseed(4321);               
		X=RandNormal(wind, Mean, Cov);
		lambda=lambda//eigval(corr(X));
		C=corr(X);
		do i=1 to ncol(C);
			corrcoef = corrcoef // C[,i];
		end;
	end;

	title "Random Matrix Theory (Normal)";
	call histogram(lambda);
	call QNTL(q,lambda,0.95);
	print q;
	call histogram(corrcoef) density={'kernel'}
		scale="count";

	mx=mean(X[,1]);
	stdX=std(X);
	print stdX;

	Create lambda var {lambda};
		append;
		close lambda;

