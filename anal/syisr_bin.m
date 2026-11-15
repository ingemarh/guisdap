function [h,raw]=syisr_bin(type,file,hdx,nd)
%function [h,raw]=syisr_bin(type,file,hdx)
% Input: type flist|guess|dump|disp
global path_GUP name_site
sites='NIO';
if isempty(name_site) & strcmp(type,'guess')
 name_site=hdx;
end
if contains(sites,name_site)
 pyro='e3d';
else
 pyro='syisrc';
end
insert(py.sys.path,int32(0),fullfile(path_GUP,'pygup'))
getbin=py.importlib.import_module(pyro);
py.importlib.reload(py.importlib.import_module(pyro));
%file='/media/mop/datamop/syisr/bin/20250822/SY_2025_08_19_22_05_11.dat1-1-134';
raw=[];
if strcmp(type,'flist')
 extra_samples=0;
 if nargin>2, extra_samples=hdx; end
 if nargin>3, fno=nd; end
 flist=cell(getbin.flist(file,int32(extra_samples)));
 tai=num2cell(timeconv(double(flist{1})','unx2tai'));
 code=num2cell(complex(uint16(flist{2}),uint16(flist{3})));
 azel=num2cell(complex(single(flist{4}),single(flist{5})));
 hdx=num2cell(uint32(flist{6}));
 nd=num2cell(uint16(flist{7}));
 h=repmat(struct('fno',fno,'tai',0,'code',0,'azel',0,'hdx',0,'nd',0),[length(tai) 1]);
 [h.tai]=tai{:};
 [h.code]=code{:};
 [h.azel]=azel{:};
 [h.hdx]=hdx{:};
 [h.nd]=nd{:};
elseif strcmp(type,'filelist')
 if nargin<3, hdx='S'; end
 h=char(getbin.filelist(file,hdx));
elseif strcmp(type,'guess')
 h=py2mat(struct(getbin.guess(file)));
elseif strcmp(type,'dump')
 dump=cell(getbin.gethdfmat(file,uint32(hdx),uint32(nd)));
 h=struct(dump{1}); iq=single(dump{2}); %iq=int16(dump{2});
 h.dt=uint64(h.dt); h.ipp=uint16(h.ipp); h.ws=uint16(h.ws);
 if strcmp(pyro,'e3d')
  [~,fname,~]=fileparts(file);
  h.ex=sprintf('ed%d',h.pw); h.st=sites(fix(h.st/1000)+1);
  raw=complex(iq(1:2:end),iq(2:2:end));
  %raw=raw-mean(raw);
 else
  h.ex=char(h.ex); h.st=char(h.st);
  raw=complex(iq(2:2:end),iq(1:2:end));
 end
elseif strcmp(type,'disp')
 head=cell(getbin.getheadmat(file));
 h=struct(head{1}); raw=struct(head{2});
 h=py2mat(h);
 raw=py2mat(raw);
else
 error('No such type')
end

function s=py2mat(s)
for field=fieldnames(s)'
 f=field{1};
 if strcmp(f(1:2),'Pa')
  s=rmfield(s,f);
 else
  v=s.(f);
  if isa(v,'py.int')
   s.(f)=int32(v);
  elseif isa(v,'py.str')
   s.(f)=char(v);
  end
 end
end
