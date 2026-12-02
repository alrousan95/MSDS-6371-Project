/* mock rows standing in for the Kaggle Ames train.csv */
data train;
  infile datalines dsd truncover;
  input Id Neighborhood :$12. GrLivArea SalePrice;
  datalines;
1,Edwards,2742,112017
2,NAmes,1657,63804
3,Edwards,1098,73062
4,BrkSide,2554,160422
5,NAmes,2090,129855
6,NAmes,1011,69905
7,Edwards,1729,82963
8,Edwards,2407,119811
9,BrkSide,669,104785
10,NAmes,2365,101618
11,BrkSide,1448,73944
12,Edwards,1920,83045
13,NAmes,2674,148227
14,NAmes,1256,94752
15,BrkSide,2775,207318
16,BrkSide,858,61784
17,NAmes,2339,172725
18,NAmes,2313,158236
19,Edwards,1776,93284
20,NAmes,2139,155052
21,BrkSide,2433,156321
22,NAmes,2217,110574
23,BrkSide,2037,92214
24,BrkSide,1335,100550
25,NAmes,1666,73565
26,NAmes,1552,127369
27,NAmes,2689,105088
28,Edwards,1559,100550
29,BrkSide,1338,83075
30,Edwards,1410,62100
31,Edwards,2471,143737
32,BrkSide,2572,149949
33,BrkSide,2782,154328
34,BrkSide,2552,196422
35,BrkSide,791,48135
36,Edwards,2425,100107
37,NAmes,1091,57060
38,NAmes,1018,60826
39,Edwards,2688,186988
40,Edwards,2643,142187
41,BrkSide,2368,78594
42,Edwards,2702,141031
43,Edwards,878,48714
44,BrkSide,2557,115424
45,BrkSide,1279,66171
46,BrkSide,1321,65325
47,NAmes,2018,111543
48,Edwards,1214,52136
49,BrkSide,2265,140105
50,NAmes,2430,79718
51,Edwards,2444,121199
52,Edwards,1724,70553
53,Edwards,684,88025
54,Edwards,2221,79058
55,BrkSide,2312,103310
56,NAmes,1404,95041
57,NAmes,2341,159187
58,NAmes,2326,104426
59,Edwards,1796,126018
60,BrkSide,2674,144483
61,BrkSide,828,65234
62,Edwards,2719,92976
63,BrkSide,681,63530
64,BrkSide,1323,92819
65,Edwards,2673,114439
66,Edwards,1791,60689
67,NAmes,2737,97949
68,BrkSide,2167,177828
69,BrkSide,833,59917
70,NAmes,2513,131850
71,NAmes,964,92320
72,NAmes,893,55444
73,Edwards,1033,68748
74,NAmes,1699,73894
75,BrkSide,1206,57039
76,Edwards,785,55109
77,BrkSide,1734,90724
78,Edwards,948,49719
79,Edwards,1009,69890
80,Edwards,2630,94486
;
run;

data train;
set train;
logsaleprice = log(saleprice);
run;
data trainNeighborhood; 
set train; 
where Neighborhood contains "Edwards"
	or Neighborhood contains "NAmes"
	or Neighborhood contains "BrkSide"; 
run; 

proc sgplot data = trainNeighborhood; 
scatter x = GrLivArea y = SalePrice / group = Neighborhood
markerattrs = (symbol=CircleFilled size=7); 
title 'Neighborhood Sale Price vs Square Footage';
run;

data trainNeighborhood;
set trainneighborhood;
logsaleprice = log(saleprice);
run;

data trainNeighborhood2;
set trainNeighborhood;
where Id ~= 524 AND Id ~= 643 AND Id ~= 725 AND Id ~= 1299 AND Id ~= 1424; 
run; 

data trainNeighborhood;
set trainneighborhood;
logGrLivArea = log(GrLivArea);
run;

proc sgplot data = trainNeighborhood; 
scatter x = logGrLivArea y = logsaleprice / group = Neighborhood
markerattrs = (symbol=CircleFilled size=7); 
title 'Neighborhood Sale Price vs Square Footage';
run;

 
