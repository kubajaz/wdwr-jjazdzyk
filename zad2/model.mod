set MONTHS := 1..3;
set PRODUCTS ordered;
set SCENARIOS := 1..100;

param rawE {1..6} >= 0;
param E_cost {p in PRODUCTS, t in MONTHS} =
  rawE[(ord(p) - 1) * 3 + t];

param S_cost {SCENARIOS, 1..6} >= 0;

param Demand {PRODUCTS} >= 0;
param ResourceLimitZ1 {MONTHS} >= 0;
param ResourceLimitZ2 {MONTHS} >= 0;

param cost_col {p in PRODUCTS, t in MONTHS} =
  if ord(p) = 1 then t else t + 3;

param warehouse_fee default 2500;
param excess_unit default 10;
param M_warehouse_big {p in PRODUCTS} := max(1100, Demand[p]);

var x {PRODUCTS, MONTHS} integer >= 0;
var s {PRODUCTS, 0..3} >= 0;
var z_bin {PRODUCTS, 1..2} binary;
var excess {PRODUCTS, 1..2} >= 0;
var d_plus {SCENARIOS} >= 0;
var d_minus {SCENARIOS} >= 0;

param epsilon_cost default 1e7;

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

subject to MAD_lin {sc in SCENARIOS}:
  sum {p in PRODUCTS, t in MONTHS}
    (S_cost[sc, cost_col[p, t]] - E_cost[p, t]) * x[p, t]
  = d_plus[sc] - d_minus[sc];

subject to CostCap:
  sum {p in PRODUCTS, t in MONTHS} E_cost[p, t] * x[p, t] +
  sum {p in PRODUCTS, tt in 1..2}
    (warehouse_fee * z_bin[p, tt] + excess_unit * excess[p, tt])
  <= epsilon_cost;

minimize ExpObj:
  sum {p in PRODUCTS, t in MONTHS} E_cost[p, t] * x[p, t] +
  sum {p in PRODUCTS, tt in 1..2}
    (warehouse_fee * z_bin[p, tt] + excess_unit * excess[p, tt]);

minimize RiskMAD:
  (1 / card(SCENARIOS)) * sum {sc in SCENARIOS} (d_plus[sc] + d_minus[sc]);

problem Task1_Cost:
  ExpObj,
  x, s, z_bin, excess,
  InitInv, Balance, Z1_use, Z2_use, WareBigM, WareExcess, ExcessCap;

problem Task2_MAD:
  RiskMAD,
  x, s, z_bin, excess, d_plus, d_minus,
  InitInv, Balance, Z1_use, Z2_use, WareBigM, WareExcess, ExcessCap,
  MAD_lin, CostCap;
