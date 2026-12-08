function [ YN ] = Taiwan_effect( lon_in , lat_in , km   )
% 此程式會讀取TWedge (台灣海岸線資料)
% 接著計算並確認給進來的經緯度與台灣海岸線的最小距離是否都大於給定的數字
% 如果皆大於給定的數字定義為1，如果皆小於給定的數字則定義為0

%lon_in = 124.45 ; lat_in = 20.12 ; km = 400 ;
load('TWedge.mat')
YN = 0 ;

for i=1:72
    dist = sqrt( ...
    ( (TWedge(i,1) - lon_in) * lon2km_lat (lat_in) ) ^ 2 + ...
    ( (TWedge(i,2) - lat_in) * lat2km_lat (lat_in) ) ^ 2 );

    if dist <= km
        YN = 1;
    end
end

