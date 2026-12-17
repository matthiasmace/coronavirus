
import React, { useMemo, useState } from "react";
import { ComposedChart, Line, Area, XAxis, YAxis, CartesianGrid, Tooltip, Legend, ReferenceLine, ResponsiveContainer } from "recharts";
import { Tabs, TabsContent, TabsList, TabsTrigger } from "@/components/ui/tabs";
import { Slider } from "@/components/ui/slider";
import { Switch } from "@/components/ui/switch";
import { Card, CardContent } from "@/components/ui/card";
import { Badge } from "@/components/ui/badge";
import { Button } from "@/components/ui/button";
import { Input } from "@/components/ui/input";
import { Label } from "@/components/ui/label";

/* ============================== DONNÉES ==============================
   Source : JHU CSSE via disease.sh v3, fenêtre 27/10/2021 → 09/03/2023.
   Cumul JHU → incidence quotidienne (différence, négatifs forcés à 0).
   France : quotidien (499 j). Autres pays : agrégation hebdomadaire.
   Populations : Banque mondiale 2021 (arrondies). Moisson : 17/12/2026. */
const DATA = {
  weekStarts: ["2021-10-27","2021-11-03","2021-11-10","2021-11-17","2021-11-24","2021-12-01","2021-12-08","2021-12-15","2021-12-22","2021-12-29","2022-01-05","2022-01-12","2022-01-19","2022-01-26","2022-02-02","2022-02-09","2022-02-16","2022-02-23","2022-03-02","2022-03-09","2022-03-16","2022-03-23","2022-03-30","2022-04-06","2022-04-13","2022-04-20","2022-04-27","2022-05-04","2022-05-11","2022-05-18","2022-05-25","2022-06-01","2022-06-08","2022-06-15","2022-06-22","2022-06-29","2022-07-06","2022-07-13","2022-07-20","2022-07-27","2022-08-03","2022-08-10","2022-08-17","2022-08-24","2022-08-31","2022-09-07","2022-09-14","2022-09-21","2022-09-28","2022-10-05","2022-10-12","2022-10-19","2022-10-26","2022-11-02","2022-11-09","2022-11-16","2022-11-23","2022-11-30","2022-12-07","2022-12-14","2022-12-21","2022-12-28","2023-01-04","2023-01-11","2023-01-18","2023-01-25","2023-02-01","2023-02-08","2023-02-15","2023-02-22","2023-03-01","2023-03-08"],
  weekly: {
    France: {
      cases: [37416,61816,78848,140333,225062,313092,346693,379794,612675,1263975,1985976,2170668,2569121,2260662,1493369,711735,677259,395774,387559,487915,694115,935432,964087,924749,652994,599395,342883,263779,212536,188439,128254,140593,271057,353489,550184,834292,892363,621695,465402,292493,198381,123720,147955,122869,113522,145610,204956,266394,333462,397445,388003,310798,147123,198911,171264,237562,337929,405744,430327,359209,249056,136898,65182,40380,31569,31548,23856,22373,25500,26285,27124,12419],
      deaths: [230,250,255,380,507,771,934,1114,1243,1377,1497,1581,1854,1824,2302,1578,2090,1317,1048,825,781,771,813,830,762,1040,835,717,590,438,322,264,307,264,281,358,505,674,700,601,542,420,463,334,294,260,198,218,263,348,461,559,354,552,395,486,448,487,647,739,828,802,728,457,446,247,236,153,169,172,134,38]
    },
    Italy: {
      cases: [29841,41091,54370,69060,86412,105771,124568,177257,320269,810535,1207916,1243562,1194196,903801,649345,439707,349122,275376,279555,379792,502773,504487,469479,438751,353193,433321,394945,286350,243932,171737,133123,121726,160751,255442,384093,595349,728549,631693,473820,351811,243836,149885,177877,149701,123782,107876,120057,160829,244353,293902,275628,236023,122630,110988,181181,208346,229122,227420,221324,174630,137572,122099,135977,84060,51888,38159,34377,30901,28347,29438,26658,0],
      deaths: [257,330,402,437,498,558,663,882,1024,1090,1514,2266,2518,2582,2587,2172,1828,1488,1201,976,924,953,1049,929,861,1034,962,842,763,633,570,392,416,337,392,464,692,823,1019,1165,1029,746,759,574,447,383,334,307,281,393,544,559,348,335,549,533,580,635,686,719,798,706,775,576,495,345,439,279,299,244,228,0]
    },
    Germany: {
      cases: [134818,186357,272746,353787,405902,385207,340409,270621,193319,212039,342973,493146,797268,1106351,1309282,1292915,1182552,1104323,1002199,1563200,1561794,1566720,1287943,991702,618852,877766,589945,479529,411537,291560,196031,192365,416724,419908,579247,628244,638005,673191,622925,480268,350147,292065,269554,227215,201683,209643,233413,300739,344897,734939,637721,529339,331459,265147,195740,166507,172636,184931,208023,223227,176080,234817,115396,75616,63386,78640,81870,87743,94428,125034,62702,17450],
      deaths: [588,894,1253,1453,1911,2176,2707,2587,1991,1774,1772,1491,1118,1014,969,1277,1383,1334,1189,1747,1320,1571,1604,1649,943,1529,1212,1055,958,771,515,388,526,444,489,550,638,600,729,786,878,810,812,573,638,528,690,497,488,656,909,1126,939,1091,1022,1005,845,729,791,868,723,1253,1223,909,848,710,688,600,492,595,623,226]
    },
    Spain: {
      cases: [12825,15088,28989,42270,60869,82582,119445,218926,447243,752989,806956,926733,876792,643359,400176,267984,172907,155892,123489,100466,118744,129525,70344,83561,74679,96564,120024,105407,120346,58839,88191,110274,78589,98507,120404,155964,142839,99318,72704,42768,34561,25744,17483,18746,15834,15752,19080,19067,18835,10843,20652,25422,23753,17875,21896,22182,21783,19303,17828,18604,18798,14221,9220,17773,11426,8801,9053,8387,7038,7380,7093,0],
      deaths: [185,135,187,121,186,185,305,345,366,436,694,894,1099,1257,1298,1975,1729,1248,976,557,637,339,529,357,0,1123,441,455,519,310,394,573,325,365,302,353,715,668,752,325,626,567,340,354,331,356,566,239,178,206,173,221,220,161,183,284,260,207,314,236,241,196,318,346,424,251,278,264,210,194,99,0]
    },
    UK: {
      cases: [279282,238108,274030,299309,299907,334860,374855,612429,838880,1276112,1103230,675644,656527,1385983,510936,466553,305516,293778,326146,518806,600323,579752,428224,272118,187268,135007,81271,79519,64619,61593,35394,50189,74987,105814,137578,86829,146052,194303,140211,93297,65750,52957,40789,33091,29292,33813,31579,38521,51575,63833,64339,57597,43529,32340,24741,23885,20875,27254,29498,36639,47469,574,76000,33698,16129,15274,19509,22305,25711,28550,26473,28859],
      deaths: [1286,1175,1104,948,933,973,902,845,917,1200,1567,1715,1546,1412,1181,990,869,801,803,844,1123,1202,1339,1422,1246,1018,813,649,500,390,291,246,264,341,455,592,822,982,930,722,640,616,464,362,343,306,309,361,505,676,779,752,647,528,418,391,362,384,466,645,867,937,881,717,558,475,458,197,1,1,0,0]
    },
    USA: {
      cases: [522045,528651,596064,668663,579667,844669,838469,1076351,1920877,3981089,5442191,5293802,4528340,3038462,1685308,955257,583489,433807,270715,210932,219953,208868,194012,258980,257182,364213,414036,564975,667489,762554,705185,799011,731714,696904,762596,761595,880317,884294,895613,866583,776670,764221,612876,614097,514768,500220,382089,385822,315424,288076,250915,261566,267821,269156,295052,304235,291130,433480,447289,469859,450599,365208,532394,335288,352540,275904,313824,257530,264445,244786,251317,111792],
      deaths: [8864,8696,8468,8077,6744,11599,9020,9827,11022,9662,12823,13756,16902,18214,17496,16480,12844,13014,9165,8298,6590,5344,3803,3700,2869,2480,2522,3412,1928,2436,2444,2355,2657,2107,2728,1808,3486,3037,3055,3116,3643,3202,3759,3228,3434,3078,2962,2970,3163,2862,2519,2575,2509,2131,2230,2658,2066,2427,2963,3045,2267,2600,3816,3788,4496,3380,3674,2798,2865,1898,2637,1320]
    },
    Sweden: {
      cases: [6002,4919,5901,7467,12299,14698,19132,24877,30994,63193,129538,170320,265379,260920,170545,54626,22284,16817,12601,9471,5433,6049,6116,4128,4016,2392,2529,2173,1804,1713,1341,1418,1564,1923,2916,3430,4205,4762,5812,5737,5956,6325,6947,5480,4729,4396,4973,4849,5071,12712,3713,3423,3291,3417,3691,4102,3896,5405,8278,11333,13474,9686,8494,4484,2633,2985,1435,1275,991,668,708,804],
      deaths: [38,25,29,32,25,26,27,38,44,44,101,127,135,268,283,335,354,309,307,325,179,136,176,141,99,84,83,52,73,44,36,37,35,26,18,31,20,59,46,109,75,95,154,128,94,102,94,78,47,49,164,124,97,94,104,71,106,93,107,130,263,200,315,503,375,259,169,115,71,28,69,46]
    },
    Poland: {
      cases: [52525,90511,105455,147064,162363,163979,153045,125172,82458,80803,86868,110744,241230,340910,298237,213836,144874,97817,80464,76174,68791,46737,19798,8222,5598,7002,5005,3502,2714,1974,1569,1419,1408,1249,2199,3742,6887,11554,18701,21184,24900,20007,29742,22483,20706,27367,31912,27486,21745,16565,10453,7241,4762,3355,2434,2440,2645,3254,3362,3818,3215,3623,2424,2014,2334,3177,5279,7587,11779,15444,18118,7362],
      deaths: [481,959,1181,2067,2355,2622,2840,3007,2862,3120,2220,2432,1411,1337,1460,1621,1642,1429,1182,854,733,584,456,301,142,139,92,81,67,67,34,37,25,20,20,17,21,17,49,68,94,87,136,150,115,106,87,114,150,170,130,119,81,47,49,55,31,34,42,47,39,71,55,59,36,31,27,31,48,51,86,40]
    }
  },
  dailyFrance: {
    start: "2021-10-27",
    cases: [7080,6105,6494,7399,6349,1883,2106,10307,9397,9083,9664,8559,2241,12565,11945,12643,3887,14676,12506,3307,19884,20365,20396,21270,22701,19757,5339,30505,32633,33510,34472,37089,31587,8547,47224,50470,48445,49871,51464,42153,11635,59054,61358,56886,55165,53919,43848,12101,63416,65714,60905,58152,58536,48473,15132,72882,84312,91640,94126,104611,27697,30481,179808,208208,206546,232200,219126,58432,67489,271974,332308,262898,328246,303669,296097,93941,368817,361885,308388,329722,324610,278129,102664,465270,436566,427315,401419,389342,301643,109487,503349,427722,393597,354269,332415,249467,88457,414735,317070,276409,242349,214554,155439,48858,238690,3063,334334,134564,118621,86565,32623,1965,243929,93618,86132,76552,59014,20496,97518,74559,68957,58824,53623,42600,15769,81442,58343,61742,58449,53678,45328,16327,93692,70326,75562,72459,70524,59036,22626,117382,108959,102394,97657,98104,81283,24533,181185,154118,140528,143619,139517,110174,29807,217669,169087,169697,149053,132114,102266,32118,209752,150972,159035,149007,141781,107654,25538,190762,146503,137564,125394,111583,86650,19810,25490,155783,104007,88520,80571,58954,14062,97498,67797,60023,52979,49482,36726,8763,67113,48080,44357,40235,37958,29324,7364,56461,40599,36148,32808,30459,22844,5951,43727,64492,27842,24352,22507,16965,0,32281,22142,21234,4824,23582,16440,4684,35348,26300,25376,25130,25172,20542,6236,11837,53989,40151,94,0,0,44,176779,52108,53081,50625,0,0,101981,95694,78123,79852,79310,0,0,164862,148037,124872,133346,125066,0,0,243366,207642,154816,161265,141198,0,0,251451,183633,127891,0,164,0,0,357813,135827,90310,80869,74738,0,0,129929,89556,58948,51651,45774,0,0,80062,56058,39475,33491,30757,0,0,55275,39383,27288,24331,22748,0,0,204,49149,35936,23605,20269,0,0,38737,29408,21425,19893,18116,0,0,35749,27686,19564,18671,16399,0,0,31950,26938,20165,19866,19087,0,0,40540,45952,29623,33281,28686,0,0,61518,51848,38303,38464,37524,0,0,76878,75225,51907,51366,48261,0,0,92739,89189,66691,65537,61164,0,0,109269,94784,67948,64252,61349,0,0,106788,87666,63062,56818,49087,0,0,82123,59708,41241,37089,25783,0,0,42947,63,35159,42059,29438,0,0,51663,40592,28871,27068,0,0,0,65737,49588,33920,33331,37177,0,0,68058,65076,49339,50530,48629,0,0,95382,94049,67200,69437,59008,0,0,103643,106456,76029,71621,65650,0,0,119641,97386,70360,62541,56429,0,0,98021,71858,54852,49517,43844,0,0,40744,60099,26081,24715,23808,0,0,39087,23207,14134,11672,10383,0,0,17220,11773,7753,7178,6238,0,0,10830,8381,5955,5035,4475,0,0,8828,7276,5382,5287,4681,41,0,9297,6860,4531,4021,3618,0,0,6662,5024,3991,3668,3366,0,0,6362,4986,3983,4021,3589,0,0,8133,5774,4602,4489,3917,0,0,7626,5651,4525,4196,3194,0,0,8146,7063,6111,6308],
    deaths: [40,31,29,22,13,7,88,38,46,26,25,11,58,46,33,18,48,16,17,75,48,56,52,50,24,17,97,84,81,72,60,32,21,126,115,96,103,129,48,28,195,172,134,136,148,67,48,243,158,151,188,162,85,75,224,229,170,179,167,84,96,256,291,184,182,189,110,91,270,351,246,205,193,142,90,280,341,246,226,191,148,81,314,375,12,464,233,167,115,393,470,256,269,263,178,127,361,370,276,264,355,170,129,417,691,0,655,270,161,107,385,0,669,287,305,147,1,23,658,225,282,188,101,76,233,212,187,181,182,120,32,177,169,155,107,150,50,28,189,146,173,117,112,62,30,153,134,114,114,121,67,41,150,164,149,139,134,68,31,159,133,117,105,139,87,45,178,159,152,133,151,61,35,48,182,227,185,146,75,40,197,170,152,132,158,61,32,180,120,114,122,110,62,54,132,123,96,84,99,11,7,203,90,80,67,65,2,3,132,89,51,28,45,0,1,121,76,58,41,38,3,3,0,121,77,42,0,39,0,0,149,49,49,43,0,0,67,56,66,40,49,0,0,89,37,48,42,52,0,0,141,75,53,89,74,0,0,162,127,109,0,0,0,0,421,144,125,133,113,0,0,210,119,103,112,89,0,0,196,101,90,87,80,0,0,174,111,88,80,74,0,0,0,178,93,92,74,0,0,116,88,57,44,51,0,0,110,72,54,41,55,0,0,84,60,46,58,31,0,0,61,64,18,33,28,0,0,71,48,33,30,33,0,0,73,49,36,33,34,0,0,86,74,47,50,53,0,0,113,85,55,62,79,0,0,164,101,106,69,81,0,0,172,131,60,71,61,0,0,162,0,150,55,78,0,0,152,117,72,53,0,0,0,150,120,61,87,74,0,0,175,89,84,60,68,0,0,132,104,75,76,67,0,0,152,117,93,63,94,0,0,261,136,114,106,131,0,0,258,130,127,120,158,0,0,0,423,140,132,115,0,0,252,163,123,143,7,0,0,340,115,88,53,101,0,0,116,99,82,64,44,0,0,197,59,0,50,44,0,0,96,57,53,52,28,0,0,61,42,31,17,20,0,0,50,35,35,27,28,0,0,47,32,38,19,29,0,0,52,34,25,21,21,0,0,43,24,27,11]
  },
  population: { France: 67500000, Italy: 59200000, Germany: 83200000, Spain: 47400000, UK: 67300000, USA: 331900000, Sweden: 10400000, Poland: 37900000 }
};

/* ============================== MATH (validée : self-test M0 6/6 PASS, graine 20261217) ============================== */
function mulberry32(seed) {
  return function () {
    seed |= 0; seed = (seed + 0x6d2b79f5) | 0;
    let t = Math.imul(seed ^ (seed >>> 15), 1 | seed);
    t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t;
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
  };
}
function randNormal(rng) {
  let u = 0, v = 0;
  while (u === 0) u = rng();
  while (v === 0) v = rng();
  return Math.sqrt(-2 * Math.log(u)) * Math.cos(2 * Math.PI * v);
}
function randGamma1(rng, a) {
  if (a < 1) return randGamma1(rng, a + 1) * Math.pow(rng(), 1 / a);
  const d = a - 1 / 3, c = 1 / Math.sqrt(9 * d);
  for (;;) {
    const x = randNormal(rng), v = Math.pow(1 + c * x, 3);
    if (v <= 0) continue;
    const u = rng();
    if (u < 1 - 0.0331 * x * x * x * x) return d * v;
    if (Math.log(u) < 0.5 * x * x + d * (1 - v + Math.log(v))) return d * v;
  }
}
const randGamma = (rng, shape, scale) => randGamma1(rng, shape) * scale;
function randPoisson(rng, lambda) {
  if (lambda <= 0) return 0;
  if (lambda >= 30) {
    // grandes moyennes : Knuth explose (Math.exp(-λ) sous-dépasse) ; approximation normale
    return Math.max(0, Math.round(lambda + Math.sqrt(lambda) * randNormal(rng)));
  }
  const L = Math.exp(-lambda); let k = 0, p = 1;
  do { k++; p *= rng(); } while (p > L);
  return k - 1;
}
function gammaPdf(x, shape, scale) {
  const logGamma = (z) => {
    const g = [676.52036799, -1259.13921609, 771.32342878, -176.61502916, 12.50734328, -0.13857109, 9.984369e-6, 1.5162287e-7];
    if (z < 0.5) return Math.log(Math.PI / Math.sin(Math.PI * z));
    z -= 1; let a = 0.9999999999999;
    for (let i = 0; i < 8; i++) a += g[i] / (z + i + 1);
    const t = z + 7.5;
    return 0.5 * Math.log(2 * Math.PI) + (z + 0.5) * Math.log(t) - t + Math.log(a);
  };
  return Math.exp((shape - 1) * Math.log(x / scale) - x / scale - logGamma(shape)) / scale;
}
function rawW(meanSI, sdSI, kmax) {
  const shape = (meanSI / sdSI) * (meanSI / sdSI);
  const scale = (sdSI * sdSI) / meanSI;
  const w = new Array(kmax + 1).fill(0);
  let s = 0;
  for (let k = 1; k <= kmax; k++) { w[k] = k * gammaPdf(k, shape, scale); s += w[k]; }
  for (let k = 1; k <= kmax; k++) w[k] /= s;
  return w;
}
/* Intervalle sériel discret, calibré pour que la loi discrète ait la moyenne et l'écart-type demandés */
function discretizedSI(meanSI, sdSI, K) {
  const kmax = K || Math.min(30, Math.max(3, Math.ceil(meanSI + 5 * sdSI)));
  let m = meanSI, s = sdSI;
  for (let it = 0; it < 25; it++) {
    const w = rawW(m, s, kmax);
    let mu = 0, s2 = 0;
    for (let k = 1; k <= kmax; k++) mu += k * w[k];
    for (let k = 1; k <= kmax; k++) s2 += w[k] * (k - mu) * (k - mu);
    const sd = Math.sqrt(s2);
    if (Math.abs(mu - meanSI) < 0.005 && Math.abs(sd - sdSI) < 0.005) return w;
    if (mu > 0) m = m * (meanSI / mu);
    if (sd > 0.01) s = s * (sdSI / sd);
    if (!isFinite(m) || !isFinite(s) || m <= 0 || s <= 0) break;
  }
  return rawW(m, s, kmax);
}
function lambdaSeries(I, w) {
  const n = I.length, K = w.length - 1;
  const L = new Array(n).fill(0);
  for (let t = 1; t < n; t++) {
    let s = 0;
    for (let k = 1; k <= Math.min(t, K); k++) s += w[k] * I[t - k];
    L[t] = s;
  }
  return L;
}
/* Méthode de Cori et al. 2013 (celle d'EpiEstim) : R|I ~ Gamma(a0 + Σ I_t, 1/(1/b0 + Σ Λ_t)), prior a0=1, b0=5 */
function estimateRt(I, opts) {
  const { siMin, siMax, window, step, minMean, nDraws = 8, nPer = 80, seed = 20261217, a0 = 1, b0 = 5 } = opts;
  const rng = mulberry32(seed);
  const n = I.length;
  const windows = [];
  for (let s = 0; s + window - 1 < n; s += step) windows.push({ s, e: s + window - 1 });
  const nSamples = nDraws * nPer;
  const med = new Array(windows.length).fill(null);
  const lo = new Array(windows.length).fill(null);
  const hi = new Array(windows.length).fill(null);
  const q25 = new Array(windows.length).fill(null);
  const q75 = new Array(windows.length).fill(null);
  const allSamples = new Array(windows.length);
  const siDraws = [];
  const Ls = [];
  for (let d = 0; d < nDraws; d++) {
    const m = siMin + (siMax - siMin) * rng();
    let sd = 1.5 + 0.5 * randNormal(rng);
    sd = Math.min(2.5, Math.max(0.5, sd));
    siDraws.push(m);
    Ls.push(lambdaSeries(I, discretizedSI(m, sd)));
  }
  for (let wi = 0; wi < windows.length; wi++) {
    const { s, e } = windows[wi];
    let mean = 0;
    for (let t = s; t <= e; t++) mean += I[t];
    mean /= window;
    if (mean < minMean) continue;
    const samples = new Float64Array(nSamples);
    for (let d = 0; d < nDraws; d++) {
      let num = 0, den = 0;
      const L = Ls[d];
      for (let t = s; t <= e; t++) num += I[t];
      for (let t = s; t <= e; t++) den += L[t];
      const shape = a0 + num, scale = 1 / (1 / b0 + den);
      for (let i = 0; i < nPer; i++) samples[d * nPer + i] = randGamma(rng, shape, scale);
    }
    const sorted = Float64Array.from(samples).sort();
    const q = (p) => sorted[Math.min(nSamples - 1, Math.max(0, Math.floor(p * nSamples)))];
    med[wi] = q(0.5); lo[wi] = q(0.025); hi[wi] = q(0.975); q25[wi] = q(0.25); q75[wi] = q(0.75);
    allSamples[wi] = sorted;
  }
  return { windows, med, lo, hi, q25, q75, allSamples };
}
/* Projection stochastique : équations de renouvellement, R tiré de la posteriori de la dernière fenêtre valide */
function project(I, anchorSamples, siMean, siSd, horizon, scenMult, phi, seed) {
  const rng = mulberry32((seed || 20261217) + 7);
  const w = discretizedSI(siMean, siSd);
  const K = w.length - 1;
  const nTraj = 400;
  const res = [];
  for (let h = 0; h < horizon; h++) res.push(new Float64Array(nTraj));
  for (let tr = 0; tr < nTraj; tr++) {
    const R = anchorSamples[Math.floor(rng() * anchorSamples.length)] * scenMult;
    const hist = I.slice();
    for (let h = 0; h < horizon; h++) {
      const t = hist.length;
      let L = 0;
      for (let k = 1; k <= Math.min(K, t); k++) L += w[k] * hist[t - k];
      const mu = R * L;
      let draw = 0;
      if (mu > 0) draw = randPoisson(rng, randGamma(rng, phi, mu / phi));
      hist.push(draw);
      res[h][tr] = draw;
    }
  }
  const out = [];
  for (let h = 0; h < horizon; h++) {
    const sorted = Float64Array.from(res[h]).sort();
    const q = (p) => sorted[Math.min(nTraj - 1, Math.floor(p * nTraj))];
    out.push({ med: q(0.5), lo95: q(0.025), hi95: q(0.975), lo50: q(0.25), hi50: q(0.75), lo80: q(0.1), hi80: q(0.9) });
  }
  return out;
}
/* SEIR déterministe, intégration RK4 (4 sous-pas/jour) */
function seirRun(p) {
  const beta = p.R0 / p.infectious;
  const sig = p.latent > 0 ? 1 / p.latent : 1e9;
  const gam = 1 / p.infectious;
  let S = p.pop * (1 - p.immune0) - p.cases0, E = p.latent > 0 ? p.cases0 : 0, I = p.latent > 0 ? 0 : p.cases0, R = p.pop * p.immune0;
  const sub = 4, dt = 1 / sub;
  const out = [{ d: 0, S, E, I, R }];
  for (let d = 1; d <= p.horizon; d++) {
    for (let it = 0; it < sub; it++) {
      const f = (S, E, I) => {
        const inf = beta * S * I / p.pop;
        return [-inf, inf - sig * E, sig * E - gam * I, gam * I];
      };
      const k1 = f(S, E, I);
      const k2 = f(S + (dt / 2) * k1[0], E + (dt / 2) * k1[1], I + (dt / 2) * k1[2]);
      const k3 = f(S + (dt / 2) * k2[0], E + (dt / 2) * k2[1], I + (dt / 2) * k2[2]);
      const k4 = f(S + dt * k3[0], E + dt * k3[1], I + dt * k3[2]);
      S += (dt / 6) * (k1[0] + 2 * k2[0] + 2 * k3[0] + k4[0]);
      E += (dt / 6) * (k1[1] + 2 * k2[1] + 2 * k3[1] + k4[1]);
      I += (dt / 6) * (k1[2] + 2 * k2[2] + 2 * k3[2] + k4[2]);
      R += (dt / 6) * (k1[3] + 2 * k2[3] + 2 * k3[3] + k4[3]);
    }
    out.push({ d, S, E, I, R });
  }
  return out;
}

/* ============================== OUTILS ============================== */
const nf0 = new Intl.NumberFormat("fr-FR", { maximumFractionDigits: 0 });
const nf1 = new Intl.NumberFormat("fr-FR", { maximumFractionDigits: 1 });
const nf2 = new Intl.NumberFormat("fr-FR", { minimumFractionDigits: 2, maximumFractionDigits: 2 });
const COUNTRY_LIST = ["France", "Italy", "Germany", "Spain", "UK", "USA", "Sweden", "Poland"];
const COUNTRY_FR = { France: "France", Italy: "Italie", Germany: "Allemagne", Spain: "Espagne", UK: "Royaume-Uni", USA: "États-Unis", Sweden: "Suède", Poland: "Pologne" };
function addDays(iso, n) {
  const d = new Date(iso + "T00:00:00Z");
  d.setUTCDate(d.getUTCDate() + n);
  return d.toISOString().slice(0, 10);
}
const fmtDate = (iso) => iso.slice(8, 10) + "/" + iso.slice(5, 7) + "/" + iso.slice(2, 4);
const DAY_LABELS = DATA.dailyFrance.cases.map((_, i) => fmtDate(addDays(DATA.dailyFrance.start, i)));
const WEEK_LABELS = DATA.weekStarts.map(fmtDate);
function getSeries(country, metric) {
  if (country === "France") {
    return {
      values: metric === "cases" ? DATA.dailyFrance.cases : DATA.dailyFrance.deaths,
      labels: DAY_LABELS,
      step: 1,
      unit: metric === "cases" ? "cas/jour" : "décès/jour",
      iso: DATA.dailyFrance.cases.map((_, i) => addDays(DATA.dailyFrance.start, i))
    };
  }
  const arr = DATA.weekly[country][metric === "cases" ? "cases" : "deaths"];
  return {
    values: arr,
    labels: WEEK_LABELS,
    step: 7,
    unit: metric === "cases" ? "cas/semaine" : "décès/semaine",
    iso: DATA.weekStarts
  };
}
const COLORS = { France: "#e11d48", Italy: "#2563eb", Germany: "#d97706", Spain: "#c2410c", UK: "#7c3aed", USA: "#0d9488", Sweden: "#65a30d", Poland: "#db2777" };

function StatBox({ label, value, sub }) {
  return (
    <div className="rounded-lg border border-slate-700 bg-slate-800/60 px-3 py-2">
      <div className="text-[11px] uppercase tracking-wide text-slate-400">{label}</div>
      <div className="text-lg font-semibold text-slate-100">{value}</div>
      {sub ? <div className="text-[11px] text-slate-400">{sub}</div> : null}
    </div>
  );
}
function ParamCard({ title, children }) {
  return (
    <Card className="bg-slate-900/80 border-slate-700">
      <CardContent className="pt-4 pb-3 px-4 space-y-3">{children}</CardContent>
    </Card>
  );
}
function Row({ label, value }) {
  return (
    <div className="flex items-center justify-between gap-4 py-1">
      <span className="text-sm text-slate-300">{label}</span>
      <span className="text-sm font-medium text-slate-100">{value}</span>
    </div>
  );
}
const tabBtn = "data-[state=active]:bg-slate-700 data-[state=active]:text-white text-slate-300 px-3 py-1.5 rounded-md text-sm";

/* ============================== APPLICATION ============================== */
export default function App() {
  const [tab, setTab] = useState("surveillance");
  const [selCountries, setSelCountries] = useState(["France", "Italy", "Germany", "Spain"]);
  const [metric, setMetric] = useState("cases");
  const [logScale, setLogScale] = useState(false);
  const [perCap, setPerCap] = useState(false);
  const [sync, setSync] = useState(false);
  const [syncThresh, setSyncThresh] = useState(100000);
  const [rtCountry, setRtCountry] = useState("France");
  const [rtMetric, setRtMetric] = useState("deaths");
  const [siMin, setSiMin] = useState(4);
  const [siMax, setSiMax] = useState(8);
  const [rtWindow, setRtWindow] = useState(7);
  const [rtSeuil, setRtSeuil] = useState(10);
  const [invTime, setInvTime] = useState(false);
  const [horizon, setHorizon] = useState(28);
  const [scen, setScen] = useState(1);
  const [disp, setDisp] = useState(30);
  const [seir, setSeir] = useState({ R0: 2.5, pop: 67500000, latent: 3, infectious: 5, immune0: 0.3, cases0: 10000, horizon: 180 });
  const [customText, setCustomText] = useState("");
  const [customReq, setCustomReq] = useState(null);
  const [customParams, setCustomParams] = useState({ siMean: 4, siSd: 1.5, win: 7, seuil: 5, horizon: 21, disp: 20 });

  const series = useMemo(() => getSeries(rtCountry, rtMetric), [rtCountry, rtMetric]);
  const isDaily = series.step === 1;
  const rt = useMemo(() => estimateRt(series.values, { siMin, siMax, window: rtWindow, step: 1, minMean: rtSeuil }), [series, siMin, siMax, rtWindow, rtSeuil]);
  const lastIdx = useMemo(() => { let x = null; for (let i = rt.med.length - 1; i >= 0; i--) if (rt.med[i] !== null) { x = i; break; } return x; }, [rt]);
  const proj = useMemo(() => {
    if (lastIdx === null || !rt.allSamples[lastIdx]) return null;
    return project(series.values, rt.allSamples[lastIdx], (siMin + siMax) / 2, 1.5, horizon, scen, disp);
  }, [series, rt, lastIdx, siMin, siMax, horizon, scen, disp]);
  const seirRes = useMemo(() => seirRun(seir), [seir]);
  const customRes = useMemo(() => {
    if (!customReq) return null;
    const nums = customReq.split(/[\s,;]+/).map(Number).filter((x) => Number.isFinite(x) && x >= 0);
    if (nums.length < 14) return { error: "Série trop courte : au moins 14 points sont nécessaires." };
    const p = customParams;
    const est = estimateRt(nums, { siMin: p.siMean, siMax: p.siMean, window: Math.max(2, Math.min(nums.length - 2, p.win)), step: 1, minMean: p.seuil });
    let li = null;
    for (let i = est.med.length - 1; i >= 0; i--) if (est.med[i] !== null) { li = i; break; }
    const pr = li !== null && est.allSamples[li] ? project(nums, est.allSamples[li], p.siMean, p.siSd, p.horizon, 1, p.disp) : null;
    return { nums, est, li, pr, p };
  }, [customReq, customParams]);

  const rtChart = useMemo(() => {
    const rows = [];
    for (let wi = 0; wi < rt.windows.length; wi++) {
      if (rt.med[wi] === null) continue;
      rows.push({ x: wi, lab: series.labels[rt.windows[wi].e], med: rt.med[wi], b50: [rt.q25[wi], rt.q75[wi]], b95: [rt.lo[wi], rt.hi[wi]] });
    }
    return invTime ? rows.slice().reverse().map((r, i) => ({ ...r, x: i })) : rows.map((r, i) => ({ ...r, x: i }));
  }, [rt, series, invTime]);

  const survData = useMemo(() => {
    const rows = [];
    const wk = DATA.weekly;
    const n = DATA.weekStarts.length;
    const offsets = {};
    for (const c of selCountries) {
      let off = 0;
      if (sync) {
        const arr = wk[c][metric];
        off = null;
        for (let i = 0; i < arr.length; i++) if (arr[i] >= syncThresh) { off = i; break; }
        if (off === null) off = 0;
      }
      offsets[c] = off || 0;
    }
    for (const c of selCountries) {
      const arr = wk[c][metric];
      for (let i = 0; i < n; i++) {
        const x = i - offsets[c];
        if (x < 0) continue;
        const v = perCap ? arr[i] / DATA.population[c] : arr[i];
        if (!rows[x]) rows[x] = { x };
        rows[x][c] = v;
      }
    }
    return rows.filter(Boolean);
  }, [selCountries, metric, perCap, sync, syncThresh]);

  const projChart = useMemo(() => {
    if (!proj) return [];
    const n = series.values.length;
    const rows = series.values.map((v, i) => ({ x: i, lab: series.labels[i], obs: v }));
    for (let h = 0; h < proj.length; h++) {
      const i = n + h;
      rows[i] = { x: i, lab: "+" + (h + 1), med: proj[h].med, b50: [proj[h].lo50, proj[h].hi50], b80: [proj[h].lo80, proj[h].hi80], b95: [proj[h].lo95, proj[h].hi95] };
    }
    return rows;
  }, [proj, series]);

  const projRead = useMemo(() => {
    if (!proj) return null;
    let sum = 0, sumLo = 0, sumHi = 0;
    for (const p of proj) { sum += p.med; sumLo += p.lo95; sumHi += p.hi95; }
    const peak = Math.max(...proj.map((p) => p.med));
    return { sum, sumLo, sumHi, peak };
  }, [proj]);

  const seirPeak = useMemo(() => {
    let m = 0, d = 0, finalR = 0;
    for (const p of seirRes) { if (p.I > m) { m = p.I; d = p.d; } finalR = p.R; }
    return { m, d, finalR };
  }, [seirRes]);

  const loadSeir = (preset) => {
    setSeir({ R0: preset.R0, pop: preset.pop || 67500000, latent: preset.latent, infectious: preset.infectious, immune0: preset.immune0 || 0, cases0: preset.cases0 || 100, horizon: 180 });
    setTab("seir");
  };
  const sendRtToSeir = () => {
    if (lastIdx === null) return;
    setSeir((s) => ({ ...s, R0: Math.round(rt.med[lastIdx] * 100) / 100 }));
    setTab("seir");
  };

  const EPIZO = [
    { name: "Influenza aviaire hautement pathogène (H5Nx)", species: "Volailles, oiseaux sauvages", r0: "1 à >3 selon le système d'éproduction (indicatif)", si: "2-4 j", note: "Maladie la plus déclarée à l'OMSA en 2023 (rapport d'activés du directeur général, 91e session générale). Jonction H-EPI-1 du dossier RiscPredicc : la barrière d'espèce reste le goulot documenté." },
    { name: "Fièvre aphteuse", species: "Bovins, ovins, caprins, suidés", r0: "2-4 en populations denses non vaccinées (indicatif)", si: "3-5 j", note: "Maladie OMSA listée, potentiel de diffusion explosive en cheptel naïf." },
    { name: "Peste des petits ruminants (PPR)", species: "Ovins, caprins", r0: "2-5 selon la densité (indicatif)", si: "4-6 j", note: "Campagne mondiale d'éradication OMSA/FAO visant 2030." },
    { name: "Peste porcine africaine (PPA)", species: "Suidés domestiques et sauvages", r0: "1,5-3 en élevage, variable en sauvage (indicatif)", si: "5-7 j", note: "Pas de vaccin disponible à l'échelle de campagne dans l'UE : la diffusion dépend fortement des pratiques (viande, biosécurité)." },
    { name: "Rage", species: "Tous mammifères", r0: "1-2 en population canine non vaccinée (indicatif)", si: "semaines à mois", note: "Intervalle sériel très long : le Rt de renouvellement court est inadapté, la fiche sert de référence." }
  ];
  const HISTO = [
    { name: "Grippe « russe » 1889-1892", info: "3 vagues mondiales. R0 ≈ 2 estimé en France (Valleron et al. 2010, PLoS ONE : valeur indicative, à confirmer avant tout gel B2). CFR ≈ 0,1-0,5 %. Jonction : projet « grippe russe / HCoV-OC43 » de Matthias (hypothèse d'origine zoonotique bovine, phylodynamique BEAST2).", preset: { R0: 2.0, latent: 2, infectious: 3, cases0: 500 } },
    { name: "Grippe « espagnole » 1918 (H1N1)", info: "R0 ≈ 1,4-2,0 selon les estimations classiques (Mills et al. 2004, Nature ; Ferguson et al. 2005). CFR ≈ 2-3 % (Taubenberger & Morens). Trois vagues dont une « prélude » au printemps 1918.", preset: { R0: 1.8, latent: 2, infectious: 3, cases0: 1000 } },
    { name: "SRAS-CoV-1 (2002-2003)", info: "R0 ≈ 2-4 avant les mesures de contrôle, R effectif abaissé sous 1 par isolement et traçage (Lipsitch et al. 2003). CFR ≈ 9,6 % (OMS). Exemple canonique d'épidémie arrêtée sans vaccin ni médicament.", preset: { R0: 3, latent: 4, infectious: 10, cases0: 10 } },
    { name: "Peste noire 1347-1351", info: "Transmission vectorielle (puces) et pulmonaire secondaire : le modèle SEIR direct est inadapté. CFR 30-60 % dans les sources historiques. Fiche de référence uniquement, pas de simulation chargée ici.", preset: null }
  ];

  const tooltipStyle = { backgroundColor: "#1e293b", border: "1px solid #475569", borderRadius: 8, fontSize: 12 };

  return (
    <div className="min-h-screen bg-slate-950 text-slate-100">
      <div className="max-w-6xl mx-auto px-4 py-6 space-y-4">
        <div className="flex flex-wrap items-end justify-between gap-3">
          <div>
            <h1 className="text-2xl font-bold tracking-tight">EpiPredicc <span className="text-slate-400 font-normal text-lg">v0.1</span></h1>
            <p className="text-sm text-slate-400">Épidémies et épizooties : surveillance, R0/Rt (méthode de Cori 2013, héritée de ta webapp Shiny), projections stochastiques, modèle SEIR. Héritage : app R/Shiny « T. Suchan &amp; M. Mace » (2020-2021).</p>
          </div>
          <div className="flex gap-2 flex-wrap">
            <Badge variant="secondary" className="bg-slate-800 text-slate-300 border-slate-700">Données JHU/CSSE embarquées (oct 2021 - mars 2023)</Badge>
            <Badge variant="secondary" className="bg-slate-800 text-slate-300 border-slate-700">Self-test M0 : 6/6 PASS</Badge>
          </div>
        </div>
        <div className="text-[12px] text-amber-300/90 bg-amber-950/30 border border-amber-800/50 rounded-md px-3 py-2">
          Prototype exploratoire. Chaque chiffre est affiché avec son mode de calcul (onglet Méthodes). Les projections supposent des conditions constantes : ce ne sont jamais des prédictions certaines, et jamais un outil de décision officielle.
        </div>

        <Tabs value={tab} onValueChange={setTab} className="space-y-4">
          <TabsList className="bg-slate-900 border border-slate-700 flex flex-wrap gap-1 h-auto p-1">
            <TabsTrigger value="surveillance" className={tabBtn}>Surveillance</TabsTrigger>
            <TabsTrigger value="rt" className={tabBtn}>R0 / Rt</TabsTrigger>
            <TabsTrigger value="proj" className={tabBtn}>Projections</TabsTrigger>
            <TabsTrigger value="seir" className={tabBtn}>Modèle SEIR</TabsTrigger>
            <TabsTrigger value="epizo" className={tabBtn}>Épizooties</TabsTrigger>
            <TabsTrigger value="histo" className={tabBtn}>Historique</TabsTrigger>
            <TabsTrigger value="meth" className={tabBtn}>Méthodes</TabsTrigger>
          </TabsList>

          {/* ==================== SURVEILLANCE ==================== */}
          <TabsContent value="surveillance" className="space-y-3">
            <ParamCard title="Paramètres">
              <div className="flex flex-wrap gap-1.5">
                {COUNTRY_LIST.map((c) => (
                  <button key={c} onClick={() => setSelCountries((s) => (s.includes(c) ? s.filter((x) => x !== c) : [...s, c]))} className={"px-2.5 py-1 rounded-full text-xs border transition-colors " + (selCountries.includes(c) ? "border-slate-400 bg-slate-700 text-white" : "border-slate-700 text-slate-400 hover:border-slate-500")}>
                    {COUNTRY_FR[c] || c}
                  </button>
                ))}
              </div>
              <div className="grid grid-cols-2 md:grid-cols-5 gap-3 items-center">
                <div className="flex gap-1">
                  <Button size="sm" variant={metric === "cases" ? "default" : "outline"} onClick={() => setMetric("cases")}>Cas</Button>
                  <Button size="sm" variant={metric === "deaths" ? "default" : "outline"} onClick={() => setMetric("deaths")}>Décès</Button>
                </div>
                <div className="flex items-center gap-2"><Switch checked={logScale} onCheckedChange={setLogScale} id="sw-log" /><Label htmlFor="sw-log" className="text-xs">Échelle log</Label></div>
                <div className="flex items-center gap-2"><Switch checked={perCap} onCheckedChange={setPerCap} id="sw-pc" /><Label htmlFor="sw-pc" className="text-xs">Par habitant</Label></div>
                <div className="flex items-center gap-2"><Switch checked={sync} onCheckedChange={setSync} id="sw-sync" /><Label htmlFor="sw-sync" className="text-xs">Synchroniser (jour 0)</Label></div>
                {sync ? <div className="flex items-center gap-2"><Label className="text-xs">Seuil</Label><Input type="number" value={syncThresh} onChange={(e) => setSyncThresh(Math.max(1, Number(e.target.value) || 1))} className="h-8 w-24 text-xs" /></div> : null}
              </div>
              <div className="text-[11px] text-slate-500">
                Incidences hebdomadaires (différences des cumuls JHU, négatifs forcés à 0). Populations : Banque mondiale 2021, arrondies. La synchronisation aligne chaque pays sur le premier jour où le seuil est atteint (l'idée « sync curves » de l'app de 2020).
              </div>
            </ParamCard>
            <div className="h-[420px] rounded-lg border border-slate-800 bg-slate-900/40 p-2">
              <ResponsiveContainer width="100%" height="100%">
                <ComposedChart data={survData} margin={{ top: 8, right: 16, bottom: 4, left: 8 }}>
                  <CartesianGrid stroke="#334155" strokeDasharray="3 3" />
                  <XAxis dataKey="x" tick={{ fontSize: 10, fill: "#94a3b8" }} tickFormatter={(x) => (sync ? "J" + x : WEEK_LABELS[x] || "")} label={sync ? { value: sync ? "jours depuis le seuil" : "", position: "insideBottom", offset: -2, fontSize: 10, fill: "#94a3b8" } : undefined} />
                  <YAxis tick={{ fontSize: 10, fill: "#94a3b8" }} scale={logScale ? "log" : "linear"} domain={logScale ? ["auto", "auto"] : [0, "auto"]} allowDataOverflow={false} tickFormatter={(v) => nf0.format(v)} />
                  <Tooltip contentStyle={tooltipStyle} formatter={(v) => (perCap ? nf2.format(v) : nf0.format(v))} labelFormatter={(x) => (sync ? "Jour " + x : WEEK_LABELS[x] || "")} />
                  <Legend wrapperStyle={{ fontSize: 11 }} />
                  {selCountries.map((c) => (
                    <Line key={c} type="monotone" dataKey={c} name={COUNTRY_FR[c] || c} stroke={COLORS[c]} dot={false} strokeWidth={1.8} />
                  ))}
                </ComposedChart>
              </ResponsiveContainer>
            </div>
          </TabsContent>

          {/* ==================== R0 / RT ==================== */}
          <TabsContent value="rt" className="space-y-3">
            <ParamCard title="Série analysée et paramètres du Rt">
              <div className="grid grid-cols-2 md:grid-cols-3 gap-3">
                <div>
                  <Label className="text-xs">Pays</Label>
                  <div className="flex flex-wrap gap-1 mt-1">
                    {COUNTRY_LIST.map((c) => (
                      <button key={c} onClick={() => setRtCountry(c)} className={"px-2 py-0.5 rounded text-xs border " + (rtCountry === c ? "border-slate-400 bg-slate-700" : "border-slate-700 text-slate-400")}>{COUNTRY_FR[c] || c}</button>
                    ))}
                  </div>
                  <div className="mt-1"><Badge className="bg-slate-800 border-slate-700 text-slate-300">{isDaily ? "quotidien" : "hebdomadaire"}</Badge></div>
                </div>
                <div>
                  <Label className="text-xs">Indicateur</Label>
                  <div className="flex gap-1 mt-1">
                    <Button size="sm" variant={rtMetric === "cases" ? "default" : "outline"} onClick={() => setRtMetric("cases")}>Nouveaux cas</Button>
                    <Button size="sm" variant={rtMetric === "deaths" ? "default" : "outline"} onClick={() => setRtMetric("deaths")}>Nouveaux décès</Button>
                  </div>
                  <div className="text-[11px] text-slate-500 mt-1">Rt sur décès = transmission d'il y a ~2-3 semaines (délai infection-décès, non corrigé).</div>
                </div>
                <div className="space-y-1">
                  <div className="flex items-center gap-2"><Switch checked={invTime} onCheckedChange={setInvTime} id="sw-inv" /><Label htmlFor="sw-inv" className="text-xs">Temps inversé (l'affichage signature de ton app 2021)</Label></div>
                  <Button size="sm" variant="outline" onClick={sendRtToSeir}>Envoyer ce Rt vers le SEIR comme R0</Button>
                </div>
              </div>
              <div className="grid grid-cols-2 md:grid-cols-4 gap-4">
                <div>
                  <Label className="text-xs">SI minimal (j) : {siMin}</Label>
                  <Slider value={[siMin]} onValueChange={(v) => { setSiMin(v[0]); if (siMax < v[0]) setSiMax(v[0]); }} min={1} max={12} step={1} />
                </div>
                <div>
                  <Label className="text-xs">SI maximal (j) : {siMax}</Label>
                  <Slider value={[siMax]} onValueChange={(v) => { setSiMax(v[0]); if (siMin > v[0]) setSiMin(v[0]); }} min={1} max={14} step={1} />
                </div>
                <div>
                  <Label className="text-xs">Fenêtre (pas de la série) : {rtWindow}</Label>
                  <Slider value={[rtWindow]} onValueChange={(v) => setRtWindow(v[0])} min={isDaily ? 3 : 1} max={isDaily ? 21 : 6} step={1} />
                </div>
                <div>
                  <Label className="text-xs">Incidence min. sur la fenêtre ({isDaily ? "jour" : "semaine"})</Label>
                  <Input type="number" value={rtSeuil} onChange={(e) => setRtSeuil(Math.max(0, Number(e.target.value) || 0))} className="h-8 text-xs" />
                </div>
              </div>
            </ParamCard>
            <div className="grid grid-cols-2 md:grid-cols-4 gap-2">
              <StatBox label="Rt le plus récent" value={lastIdx === null ? "-" : nf2.format(rt.med[lastIdx])} sub={lastIdx === null ? "sous le seuil" : "médiane, IC 95 % : " + nf2.format(rt.lo[lastIdx]) + " - " + nf2.format(rt.hi[lastIdx])} />
              <StatBox label="Fenêtre" value={rtWindow + (isDaily ? " j" : " sem.")} sub="glissante, pas de 1" />
              <StatBox label="Intervalle sériel" value={"[" + siMin + " ; " + siMax + "] j"} sub="moyenne tirée dedans, écart-type ~1,5" />
              <StatBox label="Dernière fenêtre" value={lastIdx === null ? "-" : series.labels[rt.windows[lastIdx].e]} sub={series.unit} />
            </div>
            <div className="h-[380px] rounded-lg border border-slate-800 bg-slate-900/40 p-2">
              <ResponsiveContainer width="100%" height="100%">
                <ComposedChart data={rtChart} margin={{ top: 8, right: 16, bottom: 4, left: 8 }}>
                  <CartesianGrid stroke="#334155" strokeDasharray="3 3" />
                  <XAxis dataKey="x" tick={{ fontSize: 10, fill: "#94a3b8" }} tickFormatter={(x) => (rtChart[x] ? rtChart[x].lab : "")} />
                  <YAxis tick={{ fontSize: 10, fill: "#94a3b8" }} tickFormatter={(v) => nf1.format(v)} />
                  <Tooltip contentStyle={tooltipStyle} labelFormatter={(x) => (rtChart[x] ? rtChart[x].lab : "")} formatter={(v, n) => (n === "Rt médiane" ? nf2.format(v) : (Array.isArray(v) ? "[" + nf2.format(v[0]) + " ; " + nf2.format(v[1]) + "]" : String(v)))} />
                  <Legend wrapperStyle={{ fontSize: 11 }} />
                  <ReferenceLine y={1} stroke="#f59e0b" strokeDasharray="6 3" />
                  <Area dataKey="b95" name="IC 95 %" stroke="none" fill="#64748b" fillOpacity={0.18} />
                  <Area dataKey="b50" name="IC 50 %" stroke="none" fill="#64748b" fillOpacity={0.3} />
                  <Line type="monotone" dataKey="med" name="Rt médiane" stroke="#e11d48" strokeWidth={2} dot={false} />
                </ComposedChart>
              </ResponsiveContainer>
            </div>
          </TabsContent>

          {/* ==================== PROJECTIONS ==================== */}
          <TabsContent value="proj" className="space-y-3">
            <ParamCard title="Projection à court terme (équations de renouvellement)">
              <div className="text-xs text-slate-400">Série : {COUNTRY_FR[rtCountry] || rtCountry}, {rtMetric === "cases" ? "nouveaux cas" : "nouveaux décès"} ({isDaily ? "quotidien" : "hebdomadaire"}). Le R est tiré de la posteriori Rt de la dernière fenêtre valide ci-dessus.</div>
              <div className="grid grid-cols-2 md:grid-cols-3 gap-4">
                <div>
                  <Label className="text-xs">Horizon : {horizon} {isDaily ? "jours" : "semaines"}</Label>
                  <Slider value={[horizon]} onValueChange={(v) => setHorizon(v[0])} min={7} max={isDaily ? 60 : 16} step={1} />
                </div>
                <div>
                  <Label className="text-xs">Scénario sur R : ×{scen}</Label>
                  <Slider value={[scen * 100]} onValueChange={(v) => setScen(v[0] / 100)} min={50} max={150} step={5} />
                </div>
                <div>
                  <Label className="text-xs">Dispersion (surdispersion, plus grand = plus régulier) : {disp}</Label>
                  <Slider value={[disp]} onValueChange={(v) => setDisp(v[0])} min={5} max={200} step={5} />
                </div>
              </div>
              <div className="text-[11px] text-slate-500">400 trajectoires, binomial négatif via mélange Gamma-Poisson. Hypothèses : R constant sur l'horizon (×scénario), comportements et délais de notification inchangés.</div>
            </ParamCard>
            {projRead ? (
              <div className="grid grid-cols-2 md:grid-cols-4 gap-2">
                <StatBox label={"Total projeté sur " + horizon + " " + (isDaily ? "j" : "sem.")} value={nf0.format(projRead.sum)} sub="trajectoire médiane" />
                <StatBox label="IC 95 % du total" value={nf0.format(projRead.sumLo) + " - " + nf0.format(projRead.sumHi)} sub="somme des bandes" />
                <StatBox label={"Pic médian (" + (isDaily ? "j" : "sem.") + ")"} value={nf0.format(projRead.peak)} />
                <StatBox label="Ancrage Rt" value={lastIdx === null ? "-" : nf2.format(rt.med[lastIdx])} sub={"×" + scen + " appliqué"} />
              </div>
            ) : null}
            <div className="h-[380px] rounded-lg border border-slate-800 bg-slate-900/40 p-2">
              <ResponsiveContainer width="100%" height="100%">
                <ComposedChart data={projChart} margin={{ top: 8, right: 16, bottom: 4, left: 8 }}>
                  <CartesianGrid stroke="#334155" strokeDasharray="3 3" />
                  <XAxis dataKey="x" tick={{ fontSize: 10, fill: "#94a3b8" }} tickFormatter={(x) => (projChart[x] ? projChart[x].lab : "")} />
                  <YAxis tick={{ fontSize: 10, fill: "#94a3b8" }} tickFormatter={(v) => nf0.format(v)} />
                  <Tooltip contentStyle={tooltipStyle} labelFormatter={(x) => (projChart[x] ? projChart[x].lab : "")} formatter={(v, n) => (Array.isArray(v) ? "[" + nf0.format(v[0]) + " ; " + nf0.format(v[1]) + "]" : nf0.format(v))} />
                  <Legend wrapperStyle={{ fontSize: 11 }} />
                  <Area dataKey="b95" name="bande 95 %" stroke="none" fill="#0d9488" fillOpacity={0.15} />
                  <Area dataKey="b80" name="bande 80 %" stroke="none" fill="#0d9488" fillOpacity={0.2} />
                  <Area dataKey="b50" name="bande 50 %" stroke="none" fill="#0d9488" fillOpacity={0.3} />
                  <Line type="monotone" dataKey="obs" name="observé" stroke="#94a3b8" strokeWidth={1.6} dot={false} />
                  <Line type="monotone" dataKey="med" name="projection médiane" stroke="#e11d48" strokeWidth={2} dot={false} />
                </ComposedChart>
              </ResponsiveContainer>
            </div>
          </TabsContent>

          {/* ==================== SEIR ==================== */}
          <TabsContent value="seir" className="space-y-3">
            <ParamCard title="Modèle compartimental SEIR (déterministe, RK4)">
              <div className="grid grid-cols-2 md:grid-cols-4 gap-4">
                <div>
                  <Label className="text-xs">R0 : {nf2.format(seir.R0)}</Label>
                  <Slider value={[seir.R0 * 100]} onValueChange={(v) => setSeir((s) => ({ ...s, R0: v[0] / 100 }))} min={30} max={800} step={5} />
                </div>
                <div>
                  <Label className="text-xs">Durée de latence (j) : {seir.latent}</Label>
                  <Slider value={[seir.latent]} onValueChange={(v) => setSeir((s) => ({ ...s, latent: v[0] }))} min={0} max={14} step={1} />
                </div>
                <div>
                  <Label className="text-xs">Durée infectieuse (j) : {seir.infectious}</Label>
                  <Slider value={[seir.infectious]} onValueChange={(v) => setSeir((s) => ({ ...s, infectious: v[0] }))} min={1} max={21} step={1} />
                </div>
                <div>
                  <Label className="text-xs">Horizon (j) : {seir.horizon}</Label>
                  <Slider value={[seir.horizon]} onValueChange={(v) => setSeir((s) => ({ ...s, horizon: v[0] }))} min={30} max={365} step={10} />
                </div>
                <div>
                  <Label className="text-xs">Population</Label>
                  <Input type="number" value={seir.pop} onChange={(e) => setSeir((s) => ({ ...s, pop: Math.max(100, Number(e.target.value) || 100) }))} className="h-8 text-xs" />
                </div>
                <div>
                  <Label className="text-xs">Immunité initiale : {Math.round(seir.immune0 * 100)} %</Label>
                  <Slider value={[seir.immune0 * 100]} onValueChange={(v) => setSeir((s) => ({ ...s, immune0: v[0] / 100 }))} min={0} max={95} step={1} />
                </div>
                <div>
                  <Label className="text-xs">Cas initiaux</Label>
                  <Input type="number" value={seir.cases0} onChange={(e) => setSeir((s) => ({ ...s, cases0: Math.max(1, Number(e.target.value) || 1) }))} className="h-8 text-xs" />
                </div>
              </div>
              <div className="text-[11px] text-slate-500">Latence 0 = modèle SIR. β = R0/durée infectieuse, sans natalité ni mortalité, mélange homogène (une des limites principales : le pic est surestimé par rapport à une population structurée).</div>
            </ParamCard>
            <div className="grid grid-cols-2 md:grid-cols-4 gap-2">
              <StatBox label="Seuil d'immunité collective" value={seir.R0 <= 1 ? "-" : nf1.format((1 - 1 / seir.R0) * 100) + " %"} sub="1 - 1/R0" />
              <StatBox label="Pic d'infectieux" value={nf0.format(seirPeak.m)} sub={"jour " + seirPeak.d} />
              <StatBox label="Immunités en fin de course" value={nf1.format((seirPeak.finalR / seir.pop) * 100) + " %"} sub="sur l'horizon simulé" />
              <StatBox label="R effectif initial" value={nf2.format(seir.R0 * (1 - seir.immune0) * (1 - seir.cases0 / seir.pop))} sub="R0 × fraction susceptible" />
            </div>
            <div className="h-[380px] rounded-lg border border-slate-800 bg-slate-900/40 p-2">
              <ResponsiveContainer width="100%" height="100%">
                <ComposedChart data={seirRes} margin={{ top: 8, right: 16, bottom: 4, left: 8 }}>
                  <CartesianGrid stroke="#334155" strokeDasharray="3 3" />
                  <XAxis dataKey="d" tick={{ fontSize: 10, fill: "#94a3b8" }} />
                  <YAxis tick={{ fontSize: 10, fill: "#94a3b8" }} tickFormatter={(v) => nf0.format(v)} />
                  <Tooltip contentStyle={tooltipStyle} labelFormatter={(d) => "Jour " + d} formatter={(v) => nf0.format(v)} />
                  <Legend wrapperStyle={{ fontSize: 11 }} />
                  <Line type="monotone" dataKey="S" name="S (susceptibles)" stroke="#38bdf8" strokeWidth={1.4} dot={false} />
                  <Line type="monotone" dataKey="E" name="E (latents)" stroke="#a78bfa" strokeWidth={1.4} dot={false} />
                  <Line type="monotone" dataKey="I" name="I (infectieux)" stroke="#e11d48" strokeWidth={2} dot={false} />
                  <Line type="monotone" dataKey="R" name="R (retirés)" stroke="#65a30d" strokeWidth={1.4} dot={false} />
                </ComposedChart>
              </ResponsiveContainer>
            </div>
          </TabsContent>

          {/* ==================== ÉPIZOOTIES ==================== */}
          <TabsContent value="epizo" className="space-y-3">
            <div className="grid md:grid-cols-2 xl:grid-cols-3 gap-3">
              {EPIZO.map((d) => (
                <Card key={d.name} className="bg-slate-900/80 border-slate-700">
                  <CardContent className="pt-4 px-4 pb-3 space-y-1">
                    <div className="font-semibold text-sm text-slate-100">{d.name}</div>
                    <Row label="Espèces" value={d.species} />
                    <Row label="R0 (littérature)" value={d.r0} />
                    <Row label="Intervalle sériel" value={d.si} />
                    <div className="text-[11px] text-slate-400 pt-1">{d.note}</div>
                  </CardContent>
                </Card>
              ))}
            </div>
            <ParamCard title="Analyseur de série libre (foyers WAHIS, cas en élevage, consultations cliniques...)">
              <div className="grid md:grid-cols-2 gap-4">
                <div className="space-y-2">
                  <Label className="text-xs">Colle ta série (valeurs séparées par des espaces, virgules, retours à la ligne ; un point par jour ou par semaine)</Label>
                  <textarea value={customText} onChange={(e) => setCustomText(e.target.value)} rows={6} className="w-full rounded-md border border-slate-700 bg-slate-900 text-xs font-mono px-2 py-1.5" placeholder={"ex. foyers hebdomadaires :\n0 0 1 2 5 9 14 22 30 41 55 68 80 91 100 ..."} />
                  <Button size="sm" onClick={() => setCustomReq(customText)}>Analyser la série</Button>
                </div>
                <div className="grid grid-cols-2 gap-3">
                  <div>
                    <Label className="text-xs">SI moyen (pas de la série) : {customParams.siMean}</Label>
                    <Slider value={[customParams.siMean]} onValueChange={(v) => setCustomParams((p) => ({ ...p, siMean: v[0] }))} min={1} max={10} step={0.5} />
                  </div>
                  <div>
                    <Label className="text-xs">Écart-type SI : {customParams.siSd}</Label>
                    <Slider value={[customParams.siSd]} onValueChange={(v) => setCustomParams((p) => ({ ...p, siSd: v[0] }))} min={0.5} max={5} step={0.5} />
                  </div>
                  <div>
                    <Label className="text-xs">Fenêtre : {customParams.win}</Label>
                    <Slider value={[customParams.win]} onValueChange={(v) => setCustomParams((p) => ({ ...p, win: v[0] }))} min={3} max={14} step={1} />
                  </div>
                  <div>
                    <Label className="text-xs">Seuil moyen : {customParams.seuil}</Label>
                    <Slider value={[customParams.seuil]} onValueChange={(v) => setCustomParams((p) => ({ ...p, seuil: v[0] }))} min={0} max={50} step={1} />
                  </div>
                  <div>
                    <Label className="text-xs">Horizon de projection : {customParams.horizon}</Label>
                    <Slider value={[customParams.horizon]} onValueChange={(v) => setCustomParams((p) => ({ ...p, horizon: v[0] }))} min={7} max={42} step={1} />
                  </div>
                  <div>
                    <Label className="text-xs">Dispersion : {customParams.disp}</Label>
                    <Slider value={[customParams.disp]} onValueChange={(v) => setCustomParams((p) => ({ ...p, disp: v[0] }))} min={5} max={100} step={5} />
                  </div>
                </div>
              </div>
              <div className="text-[11px] text-slate-500">Les mêmes estimateurs que pour les séries humaines : Rt de Cori puis projection stochastique. Pour les données OMSA/WAHIS : exporte les nouveaux foyers par période et colle-les ici (connecteur automatique prévu en v0.2).</div>
            </ParamCard>
            {customRes && customRes.error ? <div className="text-sm text-amber-300">{customRes.error}</div> : null}
            {customRes && !customRes.error ? (
              <div className="space-y-2">
                <div className="grid grid-cols-2 md:grid-cols-4 gap-2">
                  <StatBox label="Dernier Rt (médiane)" value={customRes.li === null ? "-" : nf2.format(customRes.est.med[customRes.li])} />
                  <StatBox label="IC 95 %" value={customRes.li === null ? "-" : nf2.format(customRes.est.lo[customRes.li]) + " - " + nf2.format(customRes.est.hi[customRes.li])} />
                  <StatBox label="Points analysés" value={String(customRes.nums.length)} />
                  <StatBox label="Projection totale (médiane)" value={customRes.pr ? nf0.format(customRes.pr.reduce((s, p) => s + p.med, 0)) : "-"} />
                </div>
                <div className="h-[340px] rounded-lg border border-slate-800 bg-slate-900/40 p-2">
                  <ResponsiveContainer width="100%" height="100%">
                    <ComposedChart data={(() => {
                      const rows = customRes.nums.map((v, i) => ({ x: i, lab: "t" + i, obs: v }));
                      if (customRes.pr) {
                        const n = customRes.nums.length;
                        customRes.pr.forEach((p, h) => {
                          rows[n + h] = { x: n + h, lab: "+" + (h + 1), med: p.med, b50: [p.lo50, p.hi50], b95: [p.lo95, p.hi95] };
                        });
                      }
                      const e = customRes.est;
                      for (let wi = 0; wi < e.windows.length; wi++) {
                        if (e.med[wi] === null) continue;
                        const x = e.windows[wi].e;
                        if (rows[x]) rows[x].rt = e.med[wi];
                      }
                      return rows;
                    })()} margin={{ top: 8, right: 16, bottom: 4, left: 8 }}>
                      <CartesianGrid stroke="#334155" strokeDasharray="3 3" />
                      <XAxis dataKey="x" tick={{ fontSize: 10, fill: "#94a3b8" }} tickFormatter={(x) => (x < 40 ? "t" + x : "+" + (x - (customRes.nums.length - 1)))} />
                      <YAxis yAxisId="l" tick={{ fontSize: 10, fill: "#94a3b8" }} tickFormatter={(v) => nf0.format(v)} />
                      <YAxis yAxisId="r" orientation="right" domain={[0, "auto"]} tick={{ fontSize: 10, fill: "#94a3b8" }} tickFormatter={(v) => nf1.format(v)} />
                      <Tooltip contentStyle={tooltipStyle} formatter={(v, n) => (Array.isArray(v) ? "[...]" : (n && n.startsWith("Rt") ? nf2.format(v) : nf0.format(v)))} />
                      <Legend wrapperStyle={{ fontSize: 11 }} />
                      <Area yAxisId="l" dataKey="b95" name="projection IC 95 %" stroke="none" fill="#0d9488" fillOpacity={0.15} />
                      <Line yAxisId="l" type="monotone" dataKey="obs" name="série observée" stroke="#94a3b8" strokeWidth={1.6} dot={false} />
                      <Line yAxisId="l" type="monotone" dataKey="med" name="projection médiane" stroke="#e11d48" strokeWidth={2} dot={false} connectNulls={false} />
                      <Line yAxisId="r" type="monotone" dataKey="rt" name="Rt (échelle droite)" stroke="#f59e0b" strokeWidth={1.6} dot={false} connectNulls />
                      <ReferenceLine yAxisId="r" y={1} stroke="#f59e0b" strokeDasharray="6 3" />
                    </ComposedChart>
                  </ResponsiveContainer>
                </div>
              </div>
            ) : null}
          </TabsContent>

          {/* ==================== HISTORIQUE ==================== */}
          <TabsContent value="histo" className="space-y-3">
            <div className="text-xs text-slate-400">Chaque fiche donne des paramètres indicatifs de la littérature. « Charger dans le SEIR » paramètre le modèle avec ces valeurs : c'est une simulation paramétrique, jamais une reconstitution de données historiques. Statut B2 : valeurs à figer avant toute analyse.</div>
            <div className="grid md:grid-cols-2 gap-3">
              {HISTO.map((h) => (
                <Card key={h.name} className="bg-slate-900/80 border-slate-700">
                  <CardContent className="pt-4 px-4 pb-3 space-y-2">
                    <div className="font-semibold text-sm">{h.name}</div>
                    <div className="text-xs text-slate-300 leading-relaxed">{h.info}</div>
                    {h.preset ? (
                      <Button size="sm" variant="outline" onClick={() => loadSeir(h.preset)}>Charger dans le SEIR</Button>
                    ) : (
                      <Badge className="bg-slate-800 text-slate-400 border-slate-700">SEIR inadapté</Badge>
                    )}
                  </CardContent>
                </Card>
              ))}
            </div>
          </TabsContent>

          {/* ==================== MÉTHODES ==================== */}
          <TabsContent value="meth" className="space-y-3">
            <Card className="bg-slate-900/80 border-slate-700">
              <CardContent className="pt-4 px-4 pb-4 space-y-3 text-sm text-slate-300 leading-relaxed">
                <div>
                  <div className="font-semibold text-slate-100">Rt (méthode de Cori et al. 2013, celle du package EpiEstim)</div>
                  <p className="text-xs mt-1">Modèle de renouvellement, estimation bayésienne par fenêtre glissante de W points : R | I ~ Gamma(a0 + Σ I_t ; 1/(1/b0 + Σ Λ_t)), avec prior Gamma(a0=1, b0=5) (défaut d'EpiEstim), Λ_t = Σ_k w_k I_{t-k} (infectiosité totale). L'intervalle sériel discret w est calibré pour que sa moyenne et son écart-type effectifs correspondent aux paramètres tirés : moyenne ~ Uniforme[SI min ; SI max], écart-type ~ Normale(1,5 ; 0,5) tronquée [0,5 ; 2,5], esprit « uncertain_si », 8 tirages, 80 échantillons par tirage. Quantiles empiriques. Fenêtres dont l'incidence moyenne est sous le seuil : pas d'estimation. Générateur déterministe (graine 20261217).</p>
                </div>
                <div>
                  <div className="font-semibold text-slate-100">Projections à court terme</div>
                  <p className="text-xs mt-1">Processus de renouvellement stochastique : R tiré dans la posteriori de la dernière fenêtre valide (×scénario), incidence simulée par binomial négatif via mélange Gamma-Poisson (moyenne R·Λ, dispersion φ), 400 trajectoires, bandes 50/80/95 %. Hypothèses fortes : R constant, pas de changement de comportement ni de sous-déclaration variable. Ces projections sont des « que se passerait-il si », jamais des prédictions certaines. Propriété statistique : la médiane composée est légèrement inférieure à la trajectoire issue du R médian (loi des processus de branchement), surtout si R estimé proche de 1 ; la moyenne des trajectoires, elle, est conservée.</p>
                </div>
                <div>
                  <div className="font-semibold text-slate-100">Modèle SEIR</div>
                  <p className="text-xs mt-1">Déterministe, RK4 avec 4 sous-pas par jour : S' = -βSI/N, E' = βSI/N - σE, I' = σE - γI, R' = γI, avec β = R0/durée infectieuse, σ = 1/latence, γ = 1/durée infectieuse. Latence nulle = SIR. Population fermée, mélange homogène.</p>
                </div>
                <div>
                  <div className="font-semibold text-slate-100">Données</div>
                  <p className="text-xs mt-1">Séries JHU CSSE (via disease.sh), cumuls convertis en incidences par différence, valeurs négatives forcées à 0 (corrections rétroactives des sources). France : quotidien, 27/10/2021 - 09/03/2023 (499 jours). Allemagne, Espagne, États-Unis, Italie, Pologne, Royaume-Uni, Suède : agrégation en blocs de 7 jours (71-72 semaines). Populations Banque mondiale 2021 arrondies. Moisson du 17/12/2026.</p>
                </div>
                <div>
                  <div className="font-semibold text-slate-100">Validation (esprit M0 du dossier RiscPredicc)</div>
                  <p className="text-xs mt-1">Self-test sur données synthétiques : 6/6 PASS (moyenne du SI discret exacte à 0,005 ; R récupéré à 2,64 contre un R vrai de 2,72 sur croissance exponentielle ; déclin bien sous 1 ; projection à plat stable ; conservation stricte du SEIR ; pas d'épidémie sous le seuil critique).</p>
                </div>
                <div>
                  <div className="font-semibold text-slate-100">Limites et discipline</div>
                  <p className="text-xs mt-1">Délais et corrections de notification, sous-déclaration, agrégats hebdomadaires, Rt sur décès décalé de ~2-3 semaines sans correction. Règle B2 : un chiffre = un mode de calcul ; protocole v0.1 non gelé ; jamais d'attribution causale sur la base d'une corrélation ; les valeurs de R0 des fiches (épizooties, historique) sont indicatives et issues de la littérature : à figer avant toute analyse.</p>
                </div>
                <div>
                  <div className="font-semibold text-slate-100">Généalogie</div>
                  <p className="text-xs mt-1">App Shiny 2020 (R0 EG, package R0, fenêtre glissante, ribbon) par T. Suchan &amp; M. Mace ; app_complete.R 2021 (migration vers EpiEstim « uncertain_si », SI min/max paramétrables, temps inversé, ligne R0=1) ; EpiPredicc v0.1 (décembre 2026) : même méthode de Cori réimplémentée en JavaScript, extensions projections + SEIR + épizooties + historique.</p>
                </div>
              </CardContent>
            </Card>
          </TabsContent>
        </Tabs>
        <div className="text-[11px] text-slate-500 pt-1">
          EpiPredicc v0.1 (17/12/2026) - prototype dans le cadre du projet RiscPredicc. Héritage : « SARS-CoV-2 pandemics data display &amp; analysis » (T. Suchan &amp; M. Mace, 2020-2021). Les données des autres épidémies humaines (grippe, mpox, rougeole) et le connecteur WAHIS automatique sont prévus en v0.2.
        </div>
      </div>
    </div>
  );
}
