set MONTHS := 1..3;
set PRODUCTS ordered;

param rawE {1..6} >= 0;
param E_cost {p in PRODUCTS, t in MONTHS} =
  rawE[(ord(p) - 1) * 3 + t];

param Demand {PRODUCTS} >= 0;
param ResourceLimitZ1 {MONTHS} >= 0;
param ResourceLimitZ2 {MONTHS} >= 0;

param warehouse_fee default 2500;
param excess_unit default 10;
param M_warehouse_big {p in PRODUCTS} := max(1100, Demand[p]);

var x {PRODUCTS, MONTHS} integer >= 0;
var s {PRODUCTS, 0..3} >= 0;
var z_bin {PRODUCTS, 1..2} binary;
var excess {PRODUCTS, 1..2} >= 0;

subject to InitInv {p in PRODUCTS}:
  s[p, 0] = 0;

subject to Balance {p in PRODUCTS, t in MONTHS}:
  s[p, t] = s[p, t - 1] + x[p, t] - (if t = 3 then Demand[p] else 0);

subject to Z1_use {m in MONTHS}:
  0.2 * x['A', m] + 0.7 * x['B', m] <= ResourceLimitZ1[m];

subject to Z2_use {m in MONTHS}:
  0.8 * x['A', m] + 0.3 * x['B', m] <= ResourceLimitZ2[m];

subject to WareBigM {p in PRODUCTS, tt in 1..2}:
  s[p, tt] <= M_warehouse_big[p] * z_bin[p, tt];

subject to WareExcess {p in PRODUCTS, tt in 1..2}:
  excess[p, tt] >= s[p, tt] - 300 * z_bin[p, tt];

subject to ExcessCap {p in PRODUCTS, tt in 1..2}:
  excess[p, tt] <= s[p, tt];

minimize TotalExpectedCost:
  sum {p in PRODUCTS, t in MONTHS} E_cost[p, t] * x[p, t] +
  sum {p in PRODUCTS, tt in 1..2}
    (warehouse_fee * z_bin[p, tt] + excess_unit * excess[p, tt]);
