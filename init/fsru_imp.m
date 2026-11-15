function f=fsru_imp(d1,d2,plotit)
global p_dtau path_GUP
adc_rate=104;
load(fullfile(path_GUP,'matfiles','fsru_impulses'))
f1=eval(sprintf('i%d',d1));
f2=eval(sprintf('i%d',d2));
lf2=length(f2);

%fill f2 with zeros
f2z=reshape([row(f2);zeros(d1-1,lf2)],[],1);
f2z([end-d1+1:end])=[];

ff=conv(col(f1),f2z,'full');
f=get_impresp_dec(ff,p_dtau,adc_rate);

if nargin>2
lf1=length(f1);
lff=length(ff);
lf=length(f);
subplot(3,1,1), plot((0:lf1-1)/adc_rate,f1)
title(sprintf('decimation %d',d1))
subplot(3,1,2), plot((0:lf2-1)/adc_rate*d1,f2)
title(sprintf('decimation %d',d2))
subplot(3,1,3)
plot((0:lff-1)/adc_rate,ff/sum(ff)*adc_rate,(0:lf-1)*p_dtau,f/p_dtau)
title(sprintf('decimation %d',d1*d2))
end
