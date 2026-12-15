### Separation Factor

This module calculates the retention and **separation factors** for any number of peak pairs. Separation factor $\alpha$ 
(or *relative retention* in some older texts) is useful to determine the relative degree of separation between any 
two peaks in a chromatogram. It is therefore a **measure of selectivity**. For two peaks $i$ and a **later-eluting** 
$j$, $\alpha$ can be calculated as a simple ratio of retention factors $k_i$ and $k_j$. If $\alpha \le 1$, 
**no separation** between the components takes place.

$$ \alpha = k_j/k_i $$

The retention factors need the dead time $t_0$ (greater than zero). At least two peaks are needed after the dead-time
peak, or, if the dead time is entered in minutes, two peaks that elute after it; pairs with a peak at or before the dead
time are left out. A message says so when there are fewer. Next to the dead-time peak, a label shows the dead time that is used, to 3 decimals (the time of the
top of that peak as it is fitted between the data points).
