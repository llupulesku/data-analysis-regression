/* Simulated wine-like data (90 rows, the anonymous tier cap is 100), same variable names as wine_quality.sas */
data winenew3;
  call streaminit(2023);
  do i = 1 to 90;
    volatile_acidity = round(0.2 + rand('uniform')*1.2, 0.01);
    chlorides = round(0.03 + rand('uniform')*0.2, 0.001);
    total_sulfur_dioxide = round(10 + rand('uniform')*100, 1);
    sulphates = round(0.4 + rand('uniform')*1.0, 0.01);
    alcohol = round(9 + rand('uniform')*4, 0.1);
    quality = round(2 + 0.45*alcohol - 1.2*volatile_acidity + 0.8*sulphates + rand('normal')*0.6);
    output;
  end;
  drop i;
run;

proc surveyselect data=winenew3 out=xv_all seed=45687 samprate=0.75 outall;
run;

data xv_all;
  set xv_all;
  if selected then new_y=quality;
run;

proc reg data = xv_all noprint;
model new_y = volatile_acidity chlorides total_sulfur_dioxide sulphates alcohol;
output out=outm1(where=(new_y=.)) p=yhat;
run;

/* As written: std(d) is labelled rmse */
data outm1_sum;
  set outm1;
  d=quality-yhat;
  absd=abs(d);
  sqd=d*d;
run;

proc summary data=outm1_sum;
var d absd sqd;
output out=outm1_stats std(d)=rmse mean(absd)=mae mean(d)=mean_d mean(sqd)=mse n(d)=n;
run;

data compare;
  set outm1_stats;
  rmse_as_written = rmse;
  rmse_root_mean_square = sqrt(mse);
  keep n mean_d mae rmse_as_written rmse_root_mean_square;
run;

proc print data=compare;
run;
