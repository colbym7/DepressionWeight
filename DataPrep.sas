libname notsas xport '/home/u63737779/Stat251notsas/P_DPQ.XPT';
libname stat251 '/home/u63737779/Stat251';
proc copy in=notsas out=stat251;
run; *upload depression data;


libname notsas xport '/home/u63737779/Stat251notsas/P_WHQ.XPT';
libname stat251 '/home/u63737779/Stat251';
proc copy in=notsas out=stat251;
run;


*weight and depression comparison;
proc sort data=stat251.p_whq;
by seqn;
run;

proc sort data=stat251.p_dpq;
by seqn;
run;
data depressweight; merge stat251.p_whq (in=a) stat251.p_dpq (in=b);
if a and b;
if dpq020 in(1,2,3) then depressed2=1;
else if dpq020 = 0 then depressed2 = 0;
else if dpq020 in(7,9,.) then depressed2 = .;

if whd020 in(7777, 9999, .) then weightnow = .;
else weightnow = whd020;

if whd050 in(7777, 9999, .) then weightbefore = .;
else weightbefore = whd050;

weightdif = weightnow-weightbefore;
run;


proc sort data=depressweight;
by depressed2;
run;

proc means data=depressweight;
var heightnow weightnow weightbefore weightdif;
by depressed2;
run;

data stat251.stat251project; set depressweight;
keep seqn depressed2 weightdif weightnow weightbefore;
run;
proc contents data=stat251project;
run;

proc print data=stat251project (obs=25);
run;

proc export data=stat251.stat251project
    outfile="/home/u63737779/projectdata.xlsx"
    dbms=xlsx;
    sheet="First Data";
run;