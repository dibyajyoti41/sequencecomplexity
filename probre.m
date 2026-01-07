clear
%This is a post processing code for generating probability distribution of p(R_{end},N_{c}) as in Fig5
numFiles = 5;
coln=6;
con = cell(1, numFiles);
varia= [1 2 3 6 9];



%for i = 1:numFiles
 
for i = 3:3

filename = sprintf('sba%db%dnptotfin.dat', varia(i),varia(i)); 

    data = importdata(filename);          
    con{i} = data;              
end
  iter=1;
 res=[];

 ress2=zeros(numFiles,iter,22);
     for j1=3:3
 numel=length(con{1,j1});

 t=0.5;
 eab=0;
 %for jij=1:iter
 
 ea=-3;
 

 
for j=1:iter
     sum1=0;
     sum2=0;
    
     sumnc=0;
     sumncp=zeros(1,26);
     sumnp=0;

     summsp=0;
     summnsp=0;
     re=zeros(1,22);  
     a1nc=zeros(1,26);
    for i=1:numel
   a2=con{1,j1}(i,1)+con{1,j1}(i,2)+1;
  sum1=sum1+con{1,j1}(i,coln)*exp(-con{1,j1}(i,1)*ea/t)*exp(-con{1,j1}(i,3)*ea/t)*exp(-con{1,j1}(i,2)*eab/t)*exp(-con{1,j1}(i,4)*eab/t); %partition function 
  sumncp(a2)=sumncp(a2)+con{1,j1}(i,coln)*(con{1,j1}(i,1)+con{1,j1}(i,2))*exp(-con{1,j1}(i,1)*ea/t)*exp(-con{1,j1}(i,3)*ea/t)*exp(-con{1,j1}(i,2)*eab/t)*exp(-con{1,j1}(i,4)*eab/t);%mutual contacts
    end
 a1nc=sumncp(:)/sum1;

 ea=ea+0.1;

 end
 

 end


eab_values = linspace(-3.1, 0, iter); % x-axis: ���� (eab)
ea_values = linspace(-3.1, 0, iter);  % y-axis: ��� (ea)

for j1 = 1:numFiles
    ress = resmsp(:, :, j1); % Dimensions: eab (rows) � ea (columns)
    ress_flipped_eab = flipud(ress);

    ress_transposed = ress_flipped_eab';

    ress_final = fliplr(ress_transposed);

    figure;
    ax = gca;
    ax.FontSize = 14;
    imagesc(eab_values, ea_values, ress_final);
    set(ax, 'YDir', 'normal'); % Ensure ea increases bottom to top
    colorbar;
    title([num2str(varia(j1)), '-', num2str(varia(j1))]);
    xlabel('\epsilon_{nsp} '); % x-axis: ����
    ylabel('\epsilon_{sp} ');   % y-axis: ���
    colormap('jet');

    saveas(gcf, ['sbmspc', num2str(varia(j1)), '.fig']);
    close(gcf);
end

