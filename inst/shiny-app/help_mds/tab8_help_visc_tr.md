### Viskozite Hesaplama

Bu modül, Yüksek Performanslı Sıvı Kromatografisi (HPLC) için hareketli faz olarak yaygın olarak kullanılan saf organik çözücüler ve karışımları için sıcaklığa bağlı dinamik viskozite $\eta$'yı (mPas cinsinden) tahmin eder. Çeşitli kaynaklardan toplanan deneysel verilerin bilinear interpolasyonuna dayalı olarak metanol (MeOH) veya asetonitril (MeCN) içeren sulu hareketli fazların viskozitelerini tahmin etmek de mümkündür.

Çeşitli organik çözücülerin dinamik viskozitesi ve yoğunluğu, Dortmund Veri Bankası'ndan (DDB, [2024](https://www.ddbst.com/calculation.html)) alınan ve LCQC ile paketlenen veriler kullanılarak hesaplanır. Özellikle, dinamik viskozite $\eta$ (mPas), deneysel olarak türetilmiş ampirik katsayılar $A_V$, $B_V$ ve $C_V$'yi kullanan **Vogel Denklemi** (García-Colín et al., [1989](https://www.doi.org/10.1103/PhysRevB.40.7040)) kullanılarak hesaplanır. Sonuç ayrıca Kelvin cinsinden $T_K$ olarak verilen sıcaklığa da bağlıdır. Katsayıların ve geçerli oldukları sıcaklık aralıklarının (**Santigrat derece cinsinden**) tam listesi aşağıda gösterilmektedir.

<table class="table table-striped table-bordered" style="font-size: 0.85em;">
<thead>
<tr>
<th style="text-align: center;">Ad</th>
<th style="text-align: center;">CAS</th>
<th style="text-align: center;">Formül</th>
<th style="text-align: center;">\(RMM\)</th>
<th style="text-align: center;">\(A_V\)</th>
<th style="text-align: center;">\(B_V\)</th>
<th style="text-align: center;">\(C_V\)</th>
<th style="text-align: center;">\(T_{min}\) (&deg;C)</th>
<th style="text-align: center;">\(T_{max}\) (&deg;C)</th>
</tr>
</thead>
<tbody>
<tr>
<td style="text-align: center;">n-Bütanol</td>
<td style="text-align: center;">71-36-3</td>
<td style="text-align: center;">C4H10O</td>
<td style="text-align: center;">74.123</td>
<td style="text-align: center;">-6.25679</td>
<td style="text-align: center;">1957.350</td>
<td style="text-align: center;">-24.9679</td>
<td style="text-align: center;">-87.15</td>
<td style="text-align: center;">199.85</td>
</tr>
<tr>
<td style="text-align: center;">İzopropanol</td>
<td style="text-align: center;">67-63-0</td>
<td style="text-align: center;">C3H8O</td>
<td style="text-align: center;">60.096</td>
<td style="text-align: center;">-9.65162</td>
<td style="text-align: center;">3602.990</td>
<td style="text-align: center;">49.2069</td>
<td style="text-align: center;">-10.15</td>
<td style="text-align: center;">77.85</td>
</tr>
<tr>
<td style="text-align: center;">Aseton</td>
<td style="text-align: center;">67-64-1</td>
<td style="text-align: center;">C3H6O</td>
<td style="text-align: center;">58.080</td>
<td style="text-align: center;">-3.37955</td>
<td style="text-align: center;">553.403</td>
<td style="text-align: center;">-46.9657</td>
<td style="text-align: center;">-90.15</td>
<td style="text-align: center;">199.85</td>
</tr>
<tr>
<td style="text-align: center;">Asetonitril</td>
<td style="text-align: center;">75-05-8</td>
<td style="text-align: center;">C2H3N</td>
<td style="text-align: center;">41.053</td>
<td style="text-align: center;">-3.15868</td>
<td style="text-align: center;">459.982</td>
<td style="text-align: center;">-78.3648</td>
<td style="text-align: center;">-40.15</td>
<td style="text-align: center;">99.85</td>
</tr>
<tr>
<td style="text-align: center;">Benzen</td>
<td style="text-align: center;">71-43-2</td>
<td style="text-align: center;">C6H6</td>
<td style="text-align: center;">78.114</td>
<td style="text-align: center;">-7.92779</td>
<td style="text-align: center;">4313.540</td>
<td style="text-align: center;">283.2900</td>
<td style="text-align: center;">-0.15</td>
<td style="text-align: center;">274.85</td>
</tr>
<tr>
<td style="text-align: center;">Kloroform</td>
<td style="text-align: center;">67-66-3</td>
<td style="text-align: center;">CHCl3</td>
<td style="text-align: center;">119.370</td>
<td style="text-align: center;">-3.65891</td>
<td style="text-align: center;">966.038</td>
<td style="text-align: center;">19.0192</td>
<td style="text-align: center;">-64.15</td>
<td style="text-align: center;">60.85</td>
</tr>
<tr>
<td style="text-align: center;">Siklohekzan</td>
<td style="text-align: center;">110-82-7</td>
<td style="text-align: center;">C6H12</td>
<td style="text-align: center;">84.162</td>
<td style="text-align: center;">-6.29460</td>
<td style="text-align: center;">2340.160</td>
<td style="text-align: center;">80.1952</td>
<td style="text-align: center;">5.85</td>
<td style="text-align: center;">234.85</td>
</tr>
<tr>
<td style="text-align: center;">Dietil Eter</td>
<td style="text-align: center;">60-29-7</td>
<td style="text-align: center;">C4H10O</td>
<td style="text-align: center;">74.123</td>
<td style="text-align: center;">-5.13316</td>
<td style="text-align: center;">1286.030</td>
<td style="text-align: center;">55.8587</td>
<td style="text-align: center;">-116.15</td>
<td style="text-align: center;">99.85</td>
</tr>
<tr>
<td style="text-align: center;">Etanol</td>
<td style="text-align: center;">64-17-5</td>
<td style="text-align: center;">C2H6O</td>
<td style="text-align: center;">46.069</td>
<td style="text-align: center;">-7.37146</td>
<td style="text-align: center;">2770.250</td>
<td style="text-align: center;">74.6787</td>
<td style="text-align: center;">-114.15</td>
<td style="text-align: center;">242.85</td>
</tr>
<tr>
<td style="text-align: center;">Etil Asetat</td>
<td style="text-align: center;">141-78-6</td>
<td style="text-align: center;">C4H8O2</td>
<td style="text-align: center;">88.106</td>
<td style="text-align: center;">-16.84550</td>
<td style="text-align: center;">25611.000</td>
<td style="text-align: center;">1302.4800</td>
<td style="text-align: center;">-0.15</td>
<td style="text-align: center;">219.85</td>
</tr>
<tr>
<td style="text-align: center;">Metanol</td>
<td style="text-align: center;">67-56-1</td>
<td style="text-align: center;">CH4O</td>
<td style="text-align: center;">32.040</td>
<td style="text-align: center;">-6.75620</td>
<td style="text-align: center;">2337.240</td>
<td style="text-align: center;">84.0853</td>
<td style="text-align: center;">-90.15</td>
<td style="text-align: center;">189.85</td>
</tr>
<tr>
<td style="text-align: center;">Tetrahidrofuran</td>
<td style="text-align: center;">109-99-9</td>
<td style="text-align: center;">C4H8O</td>
<td style="text-align: center;">72.107</td>
<td style="text-align: center;">-4.20583</td>
<td style="text-align: center;">1147.480</td>
<td style="text-align: center;">34.8631</td>
<td style="text-align: center;">-75.15</td>
<td style="text-align: center;">79.85</td>
</tr>
<tr>
<td style="text-align: center;">Su</td>
<td style="text-align: center;">7732-18-5</td>
<td style="text-align: center;">H2O</td>
<td style="text-align: center;">18.015</td>
<td style="text-align: center;">-3.71880</td>
<td style="text-align: center;">578.919</td>
<td style="text-align: center;">-137.5460</td>
<td style="text-align: center;">-0.15</td>
<td style="text-align: center;">99.85</td>
</tr>
</tbody>
</table>

Böylece, dinamik viskoziteyi hesaplamak için:

$$\eta\text{ }(mPas) = exp[A_V+(B_V/(C_V + T_K))]$$

Benzer şekilde, yoğunluk $\rho$ (kg m$^{-3}$), sıcaklığın yanı sıra 4 ampirik katsayıyı ($A$, $B$, $C$ ve $D$) içeren **DIPPR105 denklemi** aracılığıyla hesaplanır (DDB, [2024](https://www.ddbst.com/calculation.html); Silva et al., [2018](https://doi.org/10.1002/jctb.5526)). LCQC'de kullanılan bu katsayıların listesi aşağıda gösterilmektedir.

<table class="table table-striped table-bordered" style="font-size: 0.85em;">
<thead>
<tr>
<th style="text-align: center;">Ad</th>
<th style="text-align: center;">CAS</th>
<th style="text-align: center;">Formül</th>
<th style="text-align: center;">RMM</th>
<th style="text-align: center;">\(A\)</th>
<th style="text-align: center;">\(B\)</th>
<th style="text-align: center;">\(C\)</th>
<th style="text-align: center;">\(D\)</th>
<th style="text-align: center;">\(T_{min}\) (&deg;C)</th>
<th style="text-align: center;">\(T_{max}\) (&deg;C)</th>
</tr>
</thead>
<tbody>
<tr>
<td style="text-align: center;">n-Bütanol</td>
<td style="text-align: center;">71-36-3</td>
<td style="text-align: center;">C4H10O</td>
<td style="text-align: center;">74.123</td>
<td style="text-align: center;">9.87035</td>
<td style="text-align: center;">0.0998069</td>
<td style="text-align: center;">568.017</td>
<td style="text-align: center;">0.126276</td>
<td style="text-align: center;">-60.15</td>
<td style="text-align: center;">284.85</td>
</tr>
<tr>
<td style="text-align: center;">İzopropanol</td>
<td style="text-align: center;">67-63-0</td>
<td style="text-align: center;">C3H8O</td>
<td style="text-align: center;">60.096</td>
<td style="text-align: center;">74.52370</td>
<td style="text-align: center;">0.2734200</td>
<td style="text-align: center;">508.300</td>
<td style="text-align: center;">0.235299</td>
<td style="text-align: center;">-87.15</td>
<td style="text-align: center;">233.85</td>
</tr>
<tr>
<td style="text-align: center;">Aseton</td>
<td style="text-align: center;">67-64-1</td>
<td style="text-align: center;">C3H6O</td>
<td style="text-align: center;">58.080</td>
<td style="text-align: center;">57.62140</td>
<td style="text-align: center;">0.2339550</td>
<td style="text-align: center;">507.803</td>
<td style="text-align: center;">0.254167</td>
<td style="text-align: center;">-90.15</td>
<td style="text-align: center;">233.85</td>
</tr>
<tr>
<td style="text-align: center;">Asetonitril</td>
<td style="text-align: center;">75-05-8</td>
<td style="text-align: center;">C2H3N</td>
<td style="text-align: center;">41.053</td>
<td style="text-align: center;">76.91380</td>
<td style="text-align: center;">0.2678180</td>
<td style="text-align: center;">547.850</td>
<td style="text-align: center;">0.353687</td>
<td style="text-align: center;">-20.15</td>
<td style="text-align: center;">273.85</td>
</tr>
<tr>
<td style="text-align: center;">Benzen</td>
<td style="text-align: center;">71-43-2</td>
<td style="text-align: center;">C6H6</td>
<td style="text-align: center;">78.114</td>
<td style="text-align: center;">80.36820</td>
<td style="text-align: center;">0.2664570</td>
<td style="text-align: center;">561.650</td>
<td style="text-align: center;">0.287970</td>
<td style="text-align: center;">-0.15</td>
<td style="text-align: center;">287.85</td>
</tr>
<tr>
<td style="text-align: center;">Kloroform</td>
<td style="text-align: center;">67-66-3</td>
<td style="text-align: center;">CHCl3</td>
<td style="text-align: center;">119.370</td>
<td style="text-align: center;">102.95700</td>
<td style="text-align: center;">0.2312030</td>
<td style="text-align: center;">536.236</td>
<td style="text-align: center;">0.244763</td>
<td style="text-align: center;">-70.15</td>
<td style="text-align: center;">261.85</td>
</tr>
<tr>
<td style="text-align: center;">Siklohekzan</td>
<td style="text-align: center;">110-82-7</td>
<td style="text-align: center;">C6H12</td>
<td style="text-align: center;">84.162</td>
<td style="text-align: center;">30.73260</td>
<td style="text-align: center;">0.1744220</td>
<td style="text-align: center;">580.003</td>
<td style="text-align: center;">0.229418</td>
<td style="text-align: center;">7.85</td>
<td style="text-align: center;">199.85</td>
</tr>
<tr>
<td style="text-align: center;">Dietil Eter</td>
<td style="text-align: center;">60-29-7</td>
<td style="text-align: center;">C4H10O</td>
<td style="text-align: center;">74.123</td>
<td style="text-align: center;">70.63610</td>
<td style="text-align: center;">0.2678200</td>
<td style="text-align: center;">466.578</td>
<td style="text-align: center;">0.282430</td>
<td style="text-align: center;">-120.15</td>
<td style="text-align: center;">192.85</td>
</tr>
<tr>
<td style="text-align: center;">Etanol</td>
<td style="text-align: center;">64-17-5</td>
<td style="text-align: center;">C2H6O</td>
<td style="text-align: center;">46.069</td>
<td style="text-align: center;">99.39740</td>
<td style="text-align: center;">0.3107290</td>
<td style="text-align: center;">513.180</td>
<td style="text-align: center;">0.305143</td>
<td style="text-align: center;">-82.15</td>
<td style="text-align: center;">239.85</td>
</tr>
<tr>
<td style="text-align: center;">Etil Asetat</td>
<td style="text-align: center;">141-78-6</td>
<td style="text-align: center;">C4H8O2</td>
<td style="text-align: center;">88.106</td>
<td style="text-align: center;">72.56800</td>
<td style="text-align: center;">0.2475260</td>
<td style="text-align: center;">523.354</td>
<td style="text-align: center;">0.266298</td>
<td style="text-align: center;">-20.15</td>
<td style="text-align: center;">248.85</td>
</tr>
<tr>
<td style="text-align: center;">Metanol</td>
<td style="text-align: center;">67-56-1</td>
<td style="text-align: center;">CH4O</td>
<td style="text-align: center;">32.040</td>
<td style="text-align: center;">54.56600</td>
<td style="text-align: center;">0.2332110</td>
<td style="text-align: center;">513.160</td>
<td style="text-align: center;">0.208875</td>
<td style="text-align: center;">-92.15</td>
<td style="text-align: center;">239.85</td>
</tr>
<tr>
<td style="text-align: center;">Tetrahidrofuran</td>
<td style="text-align: center;">109-99-9</td>
<td style="text-align: center;">C4H8O</td>
<td style="text-align: center;">72.107</td>
<td style="text-align: center;">178.54900</td>
<td style="text-align: center;">0.3895300</td>
<td style="text-align: center;">536.671</td>
<td style="text-align: center;">0.450984</td>
<td style="text-align: center;">-70.15</td>
<td style="text-align: center;">259.85</td>
</tr>
<tr>
<td style="text-align: center;">Su</td>
<td style="text-align: center;">7732-18-5</td>
<td style="text-align: center;">H2O</td>
<td style="text-align: center;">18.015</td>
<td style="text-align: center;">0.14395</td>
<td style="text-align: center;">0.0112000</td>
<td style="text-align: center;">649.727</td>
<td style="text-align: center;">0.051070</td>
<td style="text-align: center;">-0.15</td>
<td style="text-align: center;">374.85</td>
</tr>
</tbody>
</table>


Yoğunluk hesaplaması için aşağıdaki denklem kullanılır:

$$\rho\text{ }(kg\text{ }m^{-3}) = A/B^{1+(1-T_K/C)^D}$$

**Hareketli faz bileşenlerinde** bir bileşen karışımı sağlandığında, uygun alanlarda verilen mol, kütle veya hacimsel (varsayılan) oranlarla (**Kesir Türü**) birlikte verilmelidir. Oranların toplamı 1 olmalıdır (bkz. **Toplam Fraksiyon**: toplam 1 olana kadar bir mesajla kırmızı gösterilir ve **Viskoziteyi Hesapla** düğmesi kapalı kalır; **Eşitle** düğmesi tüm oranları eşit değerlere ayarlar). Tamamen organik karışımlarda, hangi oran türü seçilirse seçilsin diğerleri hesaplanır ve çıktıya dahil edilir. Örneğin, $F_{vol}$'den $F_{mass}$ ve $F_{mol}$'e dönüşüm, her bileşen için yoğunluk $\rho$ ve bağıl moleküler kütle ($RMM$, g/mol) kullanılarak aşağıdaki gibi yapılır; ardından oranlar toplamları 1 olacak şekilde normalize edilir.

$$F_{mass} = F_{vol}\times\rho$$
$$F_{mol} = F_{mass}/RMM$$

Karışımların toplam viskozitesi $\eta_{total}$, **tamamen organik karışımlar için** *Doğrusal Karışım Kuralı* kullanılarak hesaplanır. Kısaca, her $i$ bileşeninin katkıda bulunan **mol** oranı ($F_{mol}$), saf bileşenin karşılık gelen viskozite değeriyle çarpılır ve bu şekilde elde edilen tüm bileşenler için sonuçlar toplanır.

$$\eta_{total} = \sum{F_{mol(i)}*\eta_i}$$

**Organik-su karışımları** için, su molekülleri arasındaki güçlü etkileşimler nedeniyle Doğrusal Karışım Kuralı uygulanabilir değildir (Snyder et al., [1997](https://www.doi.org/10.1002/9781118592014.app2)). Bu nedenle, LCQC *şu anda* HPLC'deki en popüler iki sulu hareketli faz olan **Metanol-Su** ve **Asetonitril-Su** için çeşitli kaynaklardan elde edilen deneysel verilerin **bilinear interpolasyonu** yoluyla bu tür karışımların viskozitesini tahmin etmekle sınırlıdır (Snyder et al., [2009](https://doi.org/10.1002/9780470508183.app1); Thompson et al., [2006](https://doi.org/10.1016/j.chroma.2006.09.006); Teutenberg et al., [2009](https://doi.org/10.1016/j.chroma.2009.09.075); Wohlfarth & Wohlfahrt, [2001](https://www.doi.org/10.1007/10639275_6)). Bu nedenle su yalnızca **bir** başka bileşenle, metanol veya asetonitril ile birlikte kullanılabilir ve deneysel veriler **20-60 &deg;C** aralığını kapsar. Giriş alanının yanında gösterilen geçerli **Sıcaklık (&deg;C)** aralığı seçilen bileşenlerden belirlenir.

---

#### Kaynakça

García-Colín, L.S., del Castillo, L.F., Goldstein, P. (1989). 'Theoretical Basis for the Vogel-Fulcher-Tammann Equation', *Physical Review B* **40** (10), pp. 7040-7044. DOI: <https://doi.org/10.1103/PhysRevB.40.7040>.

Silva, M., Vieira, B., Ottens, M. (2018). 'Preferential crystallization for the purification of similar hydrophobic polyphenols', *Journal of Chemical Technology & Biotechnology* **93** (7), pp. 1997-2010. DOI: <https://doi.org/10.1002/jctb.5526>.

Snyder, L.R., Kirkland, J.J., Glajch, J.L. (1997). 'Appendix II: Properties of Solvent Used in HPLC', In: *Practical HPLC Method Development, Second Edition*, John Wiley & Sons, USA. DOI: <https://doi.org/10.1002/9781118592014.app2>.

Snyder, L.R., Kirkland, J.J., Dolan, J.W. (2009). 'Appendix I: Properties of HPLC Solvents', In: *Introduction to Modern Liquid Chromatography*, pp. 879-886. DOI: <https://doi.org/10.1002/9780470508183.app1>.

Teutenberg, T., Wiese, S., Wagner, P., Gmehling, J. (2009). 'High-temperature liquid chromatography. Part II: Determination of the viscosities of binary solvent mixtures - Implications for liquid chromatographic separations', *Journal of Chromatography A* **1216** (48), pp. 8470-8479. DOI: <https://doi.org/10.1016/j.chroma.2009.09.075>.

Thompson, J.W., Kaiser, T.J., Jorgenson, J.W. (2006). 'Viscosity measurements of methanol-water and acetonitrile-water mixtures at pressures up to 3500 bar using a novel capillary time-of-flight viscometer', *Journal of Chromatography A* **1134** (1), pp. 201-209. DOI: <https://doi.org/10.1016/j.chroma.2006.09.006>.

Wohlfarth, C., Wohlfahrt, B. (2001). '3 Mixtures of Water and Organic Compounds', In: *Landolt-Börnstein - Group IV Physical Chemistry, Volume 18A: Pure Organometallic and Organononmetallic Liquids, Binary Liquid Mixtures*, Springer-Verlag Berlin Heidelberg. DOI: <https://doi.org/10.1007/10639275_6>.

