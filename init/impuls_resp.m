% impuls_resp.m: Calculates filter responces from ch_filter variable.
% GUISDAP v.1.60 96-05-27 Copyright Asko Huuskonen and Markku Lehtinen
%
% Calculates the filter impulse responses, based on the data saved
% in the variable ch_filter by the PS_LIFILT and PS_BUFILT routines
%
% See also: lin_filt but_filt

ch_p=[];
if iscell(ch_filter)
 for ind=1:length(ch_filter)
  if contains(char(ch_filter(ind)),'CIC')
   r=sscanf(char(ch_filter(ind)),'CIC_%g_%g_%g_d%g');
   imp=CIC91_fir_comp_coeff(r(1),r(2),r(3),r(4));
   impulsen=get_impresp_dec(imp,p_dtau,r(2)/1e6);
  elseif contains(char(ch_filter(ind)),'fsru')
   eval(sprintf('impulsen=%s;',char(ch_filter)))
  else
   impulsen=get_impresp([path_expr char(ch_filter(ind))],p_dtau)';
  end
  l1=size(ch_p,1); l2=length(impulsen);
  if ind==1 | l1>=l2
   ch_p(:,ind)=[impulsen;zeros(l1-l2,1)];
  elseif l1<l2
   ch_p((l1+1):l2,1:(ind-1))=zeros(l2-l1,ind-1);
   ch_p(:,ind)=impulsen;
  end
 end
 clear ind l1 l2 impulsen
elseif isvector(ch_filter)
 ch_p=box_filt(ch_filter);
else
 channels=find(ch_filter(1,:)==1 | ch_filter(1,:)==2); % these channels in use
 while length(channels)>0,
  filtertype=ch_filter(1,channels(1));
  BW=ch_filter(2,channels(1));
  ind=find(ch_filter(1,channels)==filtertype & ch_filter(2,channels)==BW);
  if filtertype==1,
    but_filt(BW,channels(ind));
  elseif  filtertype==2,
    lin_filt(BW,channels(ind));
  end
  channels(ind)=[];
 end
 clear filtertype BW ind channels
end
if ~isempty(ch_decimation)
 %same boxcar on all channels sofar
 boxc=zeros(prod(ch_decimation)-1,1); boxc(1:ch_decimation(2):end)=1;
 ch_p=conv2(ch_p,boxc/ch_decimation(1),'full');
 clear boxc
end
