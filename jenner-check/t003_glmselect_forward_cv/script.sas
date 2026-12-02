/* mock rows standing in for the Kaggle Ames data behind train2 */
data train2;
  infile datalines dsd truncover;
  input Id Neighborhood :$12. MSZoning :$12. LotShape :$12. LotConfig :$12. Condition1 :$12. Condition2 :$12. BldgType :$12. HouseStyle :$12. RoofStyle :$12. BsmtFinType1 :$12. HeatingQC :$12. CentralAir :$12. Electrical :$12. KitchenQual :$12. GarageType :$12. GarageFinish :$12. SaleType :$12. OverallQual OverallCond YearBuilt YearRemodAdd BsmtFinSF1 BsmtFinSF2 BsmtUnfSF GrLivArea FullBath HalfBath BedroomAbvGr TotRmsAbvGrd Fireplaces GarageCars GarageArea WoodDeckSF OpenPorchSF EnclosedPorch ScreenPorch PoolArea YrSold SalePrice;
  datalines;
1,Edwards,RL,IR1,Inside,Feedr,Feedr,1Fam,1.5Fin,Gable,GLQ,Ex,N,SBrkr,Gd,Detchd,RFn,WD,4,7,1963,1972,208,0,500,2742,1,0,4,5,2,3,780,0,0,80,0,0,2007,112017
2,NAmes,FV,Reg,Corner,Artery,Norm,Duplex,1Story,Hip,GLQ,TA,Y,SBrkr,Gd,Attchd,Unf,WD,3,4,1936,1941,650,0,210,1657,3,0,3,6,2,2,544,200,60,0,0,0,2008,63804
3,Edwards,RM,Reg,Inside,Norm,Feedr,Duplex,1.5Fin,Gable,GLQ,Ex,Y,FuseA,Gd,Attchd,Fin,New,4,3,1992,2010,187,0,516,1098,3,0,1,7,2,0,18,100,0,0,0,0,2007,73062
4,BrkSide,RM,Reg,Corner,Norm,Norm,TwnhsE,2Story,Hip,ALQ,TA,N,SBrkr,Ex,Detchd,RFn,WD,5,4,1972,2000,193,150,58,2554,3,0,5,7,0,0,19,100,0,80,0,0,2008,160422
5,NAmes,RL,IR2,Inside,Feedr,Norm,1Fam,1.5Fin,Hip,ALQ,Ex,Y,FuseA,TA,Detchd,RFn,New,8,7,1926,1952,411,0,18,2090,1,1,1,7,1,0,48,0,60,80,120,0,2006,129855
6,NAmes,RL,IR1,Corner,Feedr,Norm,1Fam,1.5Fin,Gable,ALQ,Gd,N,FuseA,TA,BuiltIn,Unf,WD,8,7,1942,1947,702,150,708,1011,3,0,4,7,1,1,259,100,60,80,120,0,2007,69905
7,Edwards,RM,IR1,Corner,Artery,Norm,1Fam,1.5Fin,Gable,ALQ,Gd,N,FuseA,Gd,Detchd,RFn,WD,6,3,1999,2005,753,150,704,1729,2,0,3,7,2,1,299,200,0,0,120,0,2007,82963
8,Edwards,RM,Reg,Inside,Norm,Feedr,1Fam,1.5Fin,Hip,ALQ,Ex,N,SBrkr,Ex,Detchd,Unf,COD,9,4,1933,1952,30,0,610,2407,2,0,2,8,0,1,253,200,0,0,0,0,2010,119811
9,BrkSide,FV,IR2,CulDSac,Norm,Feedr,TwnhsE,1.5Fin,Hip,ALQ,TA,N,FuseA,Gd,Attchd,Unf,New,9,3,1976,1993,247,0,335,669,2,0,5,8,2,3,772,200,0,0,120,0,2009,104785
10,NAmes,RM,IR2,CulDSac,Artery,Feedr,1Fam,1Story,Hip,Unf,Gd,Y,FuseA,Ex,Attchd,Fin,COD,5,4,1976,1977,567,0,640,2365,2,1,1,7,1,1,276,0,60,80,0,0,2010,101618
11,BrkSide,RL,Reg,CulDSac,Norm,Norm,1Fam,1Story,Hip,GLQ,Gd,Y,FuseA,Ex,BuiltIn,Unf,COD,5,3,1938,1945,733,0,245,1448,3,1,5,8,0,2,516,200,60,0,0,0,2009,73944
12,Edwards,FV,IR2,Corner,Feedr,Feedr,Duplex,1.5Fin,Hip,ALQ,Gd,Y,FuseA,Ex,BuiltIn,Unf,New,4,6,1981,1990,890,0,305,1920,2,0,1,7,1,0,45,200,60,80,0,0,2007,83045
13,NAmes,FV,IR2,CulDSac,Feedr,Norm,1Fam,1.5Fin,Gable,Unf,TA,Y,SBrkr,Ex,Attchd,Unf,COD,8,6,1928,1942,813,0,14,2674,1,1,5,10,0,1,265,200,60,0,0,0,2009,148227
14,NAmes,FV,IR2,CulDSac,Norm,Norm,Duplex,1Story,Gable,GLQ,Ex,Y,FuseA,Gd,BuiltIn,RFn,COD,8,7,1977,2004,266,0,51,1256,2,0,4,6,1,2,549,0,0,0,0,0,2008,94752
15,BrkSide,RL,IR2,Corner,Norm,Feedr,TwnhsE,2Story,Hip,ALQ,Ex,Y,SBrkr,Ex,BuiltIn,RFn,COD,9,6,1962,1985,300,0,566,2775,3,0,1,6,0,0,36,0,30,0,0,0,2010,207318
16,BrkSide,RM,IR2,Inside,Norm,Feedr,Duplex,1Story,Hip,GLQ,Gd,N,SBrkr,Gd,BuiltIn,Unf,New,6,6,1928,1953,890,0,363,858,2,0,1,6,2,0,45,0,30,80,0,0,2010,61784
17,NAmes,FV,Reg,Inside,Norm,Feedr,Duplex,1.5Fin,Gable,GLQ,Gd,Y,SBrkr,Gd,Attchd,Fin,New,9,5,1966,1987,310,0,160,2339,3,1,1,5,0,1,283,0,60,0,0,0,2010,172725
18,NAmes,RL,IR2,Inside,Norm,Norm,TwnhsE,1Story,Gable,ALQ,Gd,N,FuseA,Gd,Attchd,RFn,WD,9,8,1960,1965,580,0,265,2313,1,0,1,6,1,3,808,200,60,0,0,0,2008,158236
19,Edwards,RL,Reg,Inside,Feedr,Norm,TwnhsE,2Story,Gable,GLQ,TA,N,SBrkr,Ex,Attchd,Fin,COD,5,8,2000,2002,607,0,772,1776,1,0,3,5,1,0,39,200,60,0,0,0,2006,93284
20,NAmes,RM,IR2,Inside,Feedr,Feedr,Duplex,2Story,Hip,Unf,Ex,N,SBrkr,Ex,Attchd,RFn,New,8,5,1999,2002,878,0,593,2139,3,1,1,4,0,1,277,0,0,80,0,0,2010,155052
21,BrkSide,RM,IR1,Inside,Norm,Feedr,1Fam,1Story,Hip,GLQ,Ex,N,FuseA,Ex,BuiltIn,Fin,New,9,3,1923,1941,125,0,586,2433,3,0,1,4,1,2,544,200,30,0,0,0,2007,156321
22,NAmes,FV,IR1,Inside,Norm,Norm,1Fam,1Story,Gable,ALQ,Ex,Y,FuseA,Gd,Detchd,Fin,COD,6,5,1972,1978,172,150,320,2217,2,1,2,9,1,1,261,0,60,0,0,0,2009,110574
23,BrkSide,RL,Reg,CulDSac,Artery,Norm,1Fam,1Story,Gable,ALQ,Ex,Y,SBrkr,Ex,Detchd,Unf,COD,6,4,1977,2007,686,0,798,2037,2,1,5,8,2,2,520,0,60,0,0,0,2006,92214
24,BrkSide,RM,Reg,CulDSac,Norm,Feedr,TwnhsE,1.5Fin,Gable,ALQ,Ex,N,FuseA,Ex,Attchd,Fin,WD,8,5,1997,2008,341,0,785,1335,3,1,1,9,0,2,511,200,30,0,0,0,2009,100550
25,NAmes,RM,IR1,Inside,Artery,Norm,1Fam,1Story,Gable,ALQ,TA,N,FuseA,Ex,Attchd,RFn,COD,4,4,1980,2007,448,0,616,1666,3,0,2,6,0,0,53,100,60,0,0,0,2010,73565
26,NAmes,RL,IR2,Inside,Feedr,Feedr,1Fam,1Story,Gable,ALQ,Gd,N,SBrkr,TA,Detchd,Fin,COD,8,5,2004,2004,45,0,439,1552,2,0,1,8,0,2,525,0,30,0,120,0,2008,127369
27,NAmes,RM,Reg,Corner,Feedr,Feedr,TwnhsE,1Story,Hip,GLQ,TA,Y,FuseA,Gd,Detchd,RFn,New,4,3,1998,2010,752,0,775,2689,1,1,5,7,1,3,763,0,60,0,0,0,2008,105088
28,Edwards,RM,IR2,Inside,Artery,Norm,TwnhsE,2Story,Hip,Unf,Gd,N,SBrkr,TA,Detchd,Unf,New,6,6,2003,2010,724,150,746,1559,2,1,1,6,1,2,533,100,30,0,0,0,2008,100550
29,BrkSide,RL,IR2,Corner,Feedr,Feedr,TwnhsE,1Story,Hip,GLQ,Gd,N,FuseA,Gd,Detchd,Fin,New,7,6,1943,1946,657,0,785,1338,3,0,2,5,1,0,30,200,60,0,0,0,2007,83075
30,Edwards,RM,Reg,Corner,Norm,Norm,TwnhsE,2Story,Hip,ALQ,Gd,Y,FuseA,Gd,Detchd,Fin,New,5,7,1926,1929,725,0,168,1410,1,0,1,4,2,3,772,0,0,0,0,0,2008,62100
31,Edwards,FV,IR1,Corner,Norm,Norm,1Fam,2Story,Gable,GLQ,Gd,N,SBrkr,TA,Attchd,Unf,COD,6,6,1995,2010,280,0,576,2471,3,1,5,8,0,3,752,100,30,0,0,0,2010,143737
32,BrkSide,RL,IR1,CulDSac,Norm,Feedr,Duplex,2Story,Gable,Unf,TA,Y,SBrkr,TA,Detchd,Fin,WD,9,3,1973,1986,724,150,89,2572,1,0,4,5,2,0,6,0,0,0,0,0,2007,149949
33,BrkSide,FV,Reg,CulDSac,Feedr,Norm,Duplex,1Story,Hip,ALQ,TA,N,FuseA,Ex,Attchd,Unf,New,9,3,1941,1953,408,0,499,2782,2,1,4,4,1,1,290,200,60,0,0,0,2010,154328
34,BrkSide,FV,Reg,CulDSac,Norm,Feedr,TwnhsE,1Story,Hip,GLQ,Ex,Y,FuseA,Gd,Attchd,Unf,WD,9,4,1989,2010,662,0,438,2552,3,0,5,8,2,2,517,0,60,80,120,0,2008,196422
35,BrkSide,RL,Reg,Inside,Feedr,Norm,1Fam,1Story,Hip,GLQ,Ex,N,FuseA,Ex,BuiltIn,Unf,WD,5,6,1947,1953,814,0,719,791,1,0,1,10,2,1,272,0,0,0,120,0,2008,48135
36,Edwards,RM,Reg,CulDSac,Feedr,Feedr,1Fam,1Story,Gable,Unf,Ex,Y,FuseA,TA,Detchd,Fin,COD,5,8,1966,1994,289,150,405,2425,1,1,1,8,2,2,541,0,0,0,0,0,2006,100107
37,NAmes,RL,IR2,CulDSac,Artery,Feedr,1Fam,2Story,Gable,Unf,Ex,N,FuseA,Ex,Detchd,RFn,WD,4,3,1952,1975,694,0,470,1091,1,1,4,9,1,1,294,100,0,0,0,0,2006,57060
38,NAmes,RL,IR1,CulDSac,Norm,Norm,Duplex,2Story,Gable,Unf,Ex,N,FuseA,TA,Attchd,Unf,New,3,7,2004,2010,748,0,580,1018,3,0,5,6,0,3,804,200,30,0,0,0,2007,60826
39,Edwards,RL,IR2,Corner,Norm,Norm,1Fam,2Story,Hip,GLQ,TA,Y,SBrkr,Gd,Attchd,Unf,COD,9,8,1998,2010,191,0,732,2688,2,1,5,9,0,3,774,0,30,0,0,0,2009,186988
40,Edwards,RL,IR1,Inside,Norm,Norm,TwnhsE,1.5Fin,Hip,Unf,Gd,Y,FuseA,Ex,Detchd,Unf,COD,6,6,1983,2010,332,0,435,2643,2,0,4,9,2,3,796,0,30,0,120,0,2009,142187
41,BrkSide,RL,Reg,Inside,Feedr,Norm,TwnhsE,2Story,Gable,ALQ,Gd,N,SBrkr,TA,Detchd,RFn,COD,3,3,1920,1937,318,0,226,2368,2,0,1,5,0,0,28,0,60,0,0,0,2009,78594
42,Edwards,FV,IR1,Corner,Feedr,Norm,Duplex,2Story,Gable,Unf,Gd,N,SBrkr,Ex,BuiltIn,Fin,New,5,5,1993,2002,611,0,537,2702,2,1,3,6,2,0,5,200,30,0,120,0,2010,141031
43,Edwards,FV,IR1,CulDSac,Artery,Feedr,TwnhsE,1.5Fin,Hip,Unf,Ex,Y,FuseA,TA,BuiltIn,Fin,COD,5,6,1922,1943,116,0,130,878,3,1,1,5,1,3,795,200,60,80,0,0,2008,48714
44,BrkSide,RM,IR1,Inside,Artery,Feedr,1Fam,1Story,Hip,ALQ,TA,Y,FuseA,Gd,Detchd,Unf,WD,6,5,1956,1978,494,150,778,2557,2,0,5,7,1,0,44,200,60,0,0,0,2010,115424
45,BrkSide,FV,IR2,Inside,Norm,Feedr,TwnhsE,1Story,Hip,GLQ,TA,N,FuseA,Ex,Detchd,Unf,WD,3,8,2006,2008,223,0,380,1279,1,1,1,8,0,3,777,200,60,0,0,0,2006,66171
46,BrkSide,RL,IR2,Inside,Artery,Norm,TwnhsE,1.5Fin,Hip,GLQ,Gd,N,FuseA,Gd,Detchd,Unf,COD,3,7,1988,2002,293,0,564,1321,1,1,1,6,1,1,250,0,0,0,0,0,2010,65325
47,NAmes,RL,IR2,Corner,Feedr,Feedr,Duplex,2Story,Hip,ALQ,Gd,N,SBrkr,Ex,BuiltIn,RFn,WD,5,6,1988,2002,607,0,647,2018,3,1,3,4,1,3,783,0,60,0,0,0,2010,111543
48,Edwards,RM,IR1,Corner,Feedr,Norm,Duplex,1.5Fin,Hip,ALQ,Gd,N,FuseA,TA,BuiltIn,RFn,WD,4,6,1930,1931,131,0,742,1214,2,1,4,4,0,1,268,0,0,0,120,0,2006,52136
49,BrkSide,RM,IR2,CulDSac,Feedr,Norm,1Fam,1Story,Hip,Unf,Gd,N,FuseA,Ex,Detchd,RFn,COD,8,8,1950,1959,131,0,175,2265,2,0,2,8,1,3,800,200,30,0,0,0,2009,140105
50,NAmes,RL,IR1,CulDSac,Feedr,Feedr,1Fam,2Story,Hip,ALQ,TA,N,SBrkr,TA,Attchd,Unf,COD,3,4,1932,1943,841,0,178,2430,1,0,2,7,1,0,8,200,30,0,0,0,2007,79718
51,Edwards,FV,IR1,CulDSac,Feedr,Feedr,TwnhsE,1Story,Hip,GLQ,TA,N,SBrkr,Gd,Attchd,Unf,New,7,5,1920,1922,479,150,242,2444,3,1,2,7,1,3,768,0,60,80,0,0,2008,121199
52,Edwards,RL,IR2,Corner,Feedr,Norm,Duplex,1Story,Hip,Unf,TA,Y,FuseA,Gd,BuiltIn,Unf,WD,3,6,1990,2010,570,150,206,1724,3,0,5,9,2,0,55,0,0,80,0,0,2009,70553
53,Edwards,RL,IR2,Inside,Norm,Norm,TwnhsE,2Story,Gable,GLQ,Gd,N,FuseA,Gd,Detchd,Fin,New,9,5,2008,2010,31,0,751,684,3,0,5,7,1,3,750,0,0,0,120,0,2007,88025
54,Edwards,RM,IR1,Inside,Feedr,Norm,1Fam,2Story,Hip,GLQ,Ex,N,SBrkr,TA,Attchd,RFn,COD,3,6,1940,1952,72,150,64,2221,1,0,1,5,0,0,29,0,30,0,0,0,2007,79058
55,BrkSide,RM,Reg,Corner,Artery,Norm,Duplex,2Story,Hip,ALQ,Gd,N,FuseA,Ex,Detchd,Unf,WD,6,4,1925,1927,815,0,47,2312,3,1,4,9,2,0,14,0,0,80,0,0,2006,103310
56,NAmes,RL,Reg,Inside,Artery,Feedr,TwnhsE,1.5Fin,Gable,Unf,TA,N,SBrkr,Gd,BuiltIn,Unf,New,8,6,1962,1973,178,0,341,1404,1,0,5,7,1,1,255,200,0,0,120,0,2007,95041
57,NAmes,RM,IR1,Corner,Norm,Norm,1Fam,2Story,Gable,Unf,TA,N,FuseA,Ex,BuiltIn,Fin,COD,9,5,1979,1991,364,150,662,2341,3,1,1,4,2,2,503,100,0,0,0,0,2010,159187
58,NAmes,RL,IR2,Inside,Artery,Norm,Duplex,1.5Fin,Hip,GLQ,TA,Y,SBrkr,Ex,Attchd,Unf,COD,3,3,1951,1978,595,0,617,2326,3,1,3,4,0,0,50,100,60,0,0,0,2009,104426
59,Edwards,RL,Reg,Corner,Feedr,Norm,1Fam,1.5Fin,Gable,ALQ,Gd,N,FuseA,Gd,BuiltIn,RFn,New,7,3,1956,1984,367,0,316,1796,2,1,3,6,1,2,502,0,60,80,0,0,2009,126018
60,BrkSide,FV,Reg,Inside,Norm,Feedr,TwnhsE,1Story,Gable,Unf,Gd,Y,FuseA,Gd,Attchd,Fin,WD,9,5,1926,1944,205,150,148,2674,2,1,4,6,1,1,275,200,60,0,0,0,2007,144483
61,BrkSide,FV,IR2,Corner,Artery,Feedr,Duplex,2Story,Gable,Unf,Ex,N,FuseA,Gd,Detchd,Unf,COD,6,6,1942,1972,77,150,284,828,2,1,5,10,2,3,763,0,0,0,0,0,2007,65234
62,Edwards,RL,Reg,Corner,Artery,Feedr,1Fam,1.5Fin,Gable,Unf,Ex,N,SBrkr,Gd,Attchd,Fin,WD,3,7,1983,2010,529,0,140,2719,2,0,1,7,1,1,254,100,0,80,0,0,2009,92976
63,BrkSide,FV,IR1,CulDSac,Artery,Feedr,Duplex,1.5Fin,Gable,ALQ,Gd,N,SBrkr,TA,Attchd,Fin,WD,7,3,1977,1977,327,0,165,681,3,1,2,4,2,0,50,100,60,0,0,0,2009,63530
64,BrkSide,FV,IR1,CulDSac,Feedr,Feedr,1Fam,2Story,Gable,Unf,Ex,N,FuseA,Ex,Detchd,RFn,WD,8,3,1979,1980,91,0,696,1323,2,0,1,7,2,1,271,200,0,80,0,0,2009,92819
65,Edwards,RL,Reg,Corner,Artery,Feedr,1Fam,1Story,Hip,GLQ,Gd,Y,SBrkr,Ex,Attchd,Fin,WD,3,7,1980,2010,169,150,383,2673,2,0,5,7,0,3,756,0,30,0,0,0,2010,114439
66,Edwards,RM,Reg,CulDSac,Feedr,Feedr,1Fam,1.5Fin,Hip,Unf,Ex,N,FuseA,Gd,Attchd,RFn,COD,3,5,1925,1942,444,150,602,1791,1,0,3,6,2,0,59,0,60,80,0,0,2006,60689
67,NAmes,RM,IR2,CulDSac,Norm,Feedr,Duplex,1.5Fin,Hip,ALQ,TA,Y,SBrkr,Gd,BuiltIn,Fin,WD,5,8,1920,1938,65,0,102,2737,2,1,1,10,1,0,50,0,60,0,120,0,2006,97949
68,BrkSide,RL,IR1,CulDSac,Feedr,Norm,1Fam,2Story,Gable,ALQ,Gd,Y,FuseA,Ex,BuiltIn,RFn,New,9,6,2006,2010,453,0,1,2167,3,1,2,5,0,1,280,0,0,80,0,0,2009,177828
69,BrkSide,FV,IR1,Inside,Artery,Norm,1Fam,1Story,Gable,Unf,TA,N,SBrkr,Gd,Attchd,Fin,WD,6,7,1942,1955,442,150,794,833,2,1,3,9,0,1,301,100,30,0,0,0,2007,59917
70,NAmes,RL,Reg,Inside,Norm,Feedr,TwnhsE,2Story,Hip,Unf,TA,N,SBrkr,TA,BuiltIn,RFn,WD,7,7,1941,1949,660,150,364,2513,3,0,2,8,1,3,803,100,30,0,0,0,2008,131850
71,NAmes,RL,IR2,Inside,Norm,Feedr,1Fam,2Story,Hip,GLQ,TA,Y,SBrkr,Gd,Attchd,Unf,COD,9,6,1936,1949,215,0,782,964,2,0,3,4,0,3,799,200,60,0,120,0,2010,92320
72,NAmes,RM,IR2,Inside,Norm,Norm,Duplex,2Story,Hip,Unf,Gd,Y,SBrkr,Ex,Attchd,Fin,WD,4,4,1945,1945,96,0,83,893,1,0,5,7,2,3,782,0,60,0,0,0,2006,55444
73,Edwards,RM,IR2,CulDSac,Feedr,Feedr,TwnhsE,1.5Fin,Gable,Unf,TA,Y,SBrkr,Ex,BuiltIn,Unf,COD,7,3,1993,2010,673,150,218,1033,3,0,2,5,1,3,804,100,30,0,0,0,2009,68748
74,NAmes,RM,IR1,CulDSac,Artery,Norm,Duplex,1.5Fin,Gable,GLQ,TA,Y,FuseA,Gd,Detchd,Fin,New,3,8,1998,2010,252,0,430,1699,3,1,4,4,2,2,559,200,0,0,0,0,2008,73894
75,BrkSide,FV,Reg,Corner,Artery,Norm,1Fam,1Story,Hip,Unf,Gd,N,SBrkr,Ex,BuiltIn,Fin,COD,6,7,1972,1994,850,0,796,1206,1,1,4,5,0,3,793,0,60,80,0,0,2008,57039
76,Edwards,RL,IR2,Corner,Norm,Feedr,TwnhsE,1Story,Gable,Unf,Ex,Y,SBrkr,TA,Detchd,RFn,COD,3,5,2004,2010,199,0,459,785,1,1,4,6,2,0,58,100,60,0,0,0,2007,55109
77,BrkSide,RL,IR2,CulDSac,Norm,Norm,Duplex,2Story,Gable,GLQ,Ex,Y,SBrkr,Gd,Detchd,RFn,WD,3,3,1976,1980,591,0,283,1734,1,0,4,6,1,1,298,0,0,0,0,0,2007,90724
78,Edwards,RM,IR1,Corner,Artery,Norm,1Fam,1Story,Gable,Unf,Gd,N,SBrkr,Ex,Attchd,Unf,New,3,5,1939,1948,50,150,451,948,1,0,3,6,2,3,806,0,60,0,0,0,2007,49719
79,Edwards,RM,IR1,Inside,Feedr,Feedr,TwnhsE,2Story,Gable,ALQ,Ex,Y,SBrkr,Gd,Detchd,Fin,WD,5,6,1963,1966,343,0,766,1009,1,1,1,10,1,0,20,0,0,0,120,0,2006,69890
80,Edwards,RL,Reg,CulDSac,Norm,Norm,Duplex,1Story,Hip,GLQ,Ex,N,FuseA,Gd,Detchd,Unf,WD,3,7,1935,1944,574,0,635,2630,2,0,5,4,0,1,251,0,0,80,120,0,2009,94486
;
run;

data train2;
set train2;
logsaleprice = log(SalePrice);
run;

proc glmselect data = train2 plots= all; 
class Neighborhood mszoning lotshape lotconfig condition1 condition2 bldgtype housestyle
roofstyle bsmtfintype1 heatingqc centralair electrical kitchenqual garagetype garagefinish saletype; 
model logsaleprice = overallqual overallcond yearbuilt yearremodadd bsmtfinsf1 bsmtfinsf2
bsmtunfsf grlivarea fullbath halfbath bedroomabvgr totrmsabvgrd fireplaces garagecars garagearea 
wooddecksf openporchsf enclosedporch screenporch poolarea yrsold neighborhood mszoning lotshape lotconfig condition1 condition2 bldgtype housestyle
roofstyle bsmtfintype1 heatingqc centralair electrical kitchenqual garagetype garagefinish saletype
/ selection= Forward(stop=CV) cvmethod=random(5) stat=adjrsq;
run;
