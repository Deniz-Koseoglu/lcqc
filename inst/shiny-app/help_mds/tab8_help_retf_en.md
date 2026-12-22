### Retention Factor

The retention factor $k$ is used to gauge the relative retention of an analyte compared to that of an unretained solute (such as uracil
for reversed-phase separations). It is calculated from dead time $t_0$, a.k.a. breakthrough time, using the following simple equation:

$$ k = (t_R-t_0)/t_0 $$

Typical RP separations include compounds with $k$ ranging between 1 and 10 (up to 20 for difficult separations). In addition to entering
the dead time manually (in minutes), it is possible to set the dead time as the retention time of one of the peaks by setting **Dead Time (t0) Mode**
to **Based on Peak**. At least two peaks are then needed; with a single peak, enter the dead time in minutes. The label next to the
dead-time peak shows the dead time that is used, to 3 decimals (the time of the top of that peak as it is fitted between the data points).

#### Relative Retention

Optionally, choose a **Reference Peak (Relative Retention)**: the reference (standard) peak, for example the main compound of a
test mixture. The results then also give the two relative retentions of the harmonized USP <621>, Ph. Eur. 2.2.46 and JP 2.00
for each peak $i$:

$$ r = (t_{Ri}-t_M)/(t_{Rst}-t_M) = k_i/k_{st} $$

$$ r_G = t_{Ri}/t_{Rst} $$

$r$ is the relative retention, adjusted for the dead time $t_M$ ($t_0$); $r_G$ is the unadjusted relative retention, the
"relative retention time" (RRT) of many monographs. $t_{Rst}$ is the retention time of the reference peak, which gets
$r = r_G = 1$. The reference peak must elute after the dead time. The **RRT** of the report (module **9. Reporting**) is
$r_G$ against this reference peak. With **None** (the default), no relative retention is calculated.
