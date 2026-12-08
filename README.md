# Simulasi Sebaran Eksponensial Dua Parameter

## Bagian I
Misalkan X1,X2,…,Xn adalah contoh acak berukuran 𝑛 dari sebaran Exp(μ,β).  Dan andaikan β diketahui. 

1. Lakukan simulasi untuk mengidentifikasi apakah penduga yang diperoleh pada poin 1 dan 2 bersifat tak bias, dengan n = 10
2. Lakukan simulasi untuk mengidentifikasi perbandingan ragam kedua penduga tersebut, dengan n = 10
3. Lakukan simulasi untuk mengidentifikasi efek dari ukuran contoh (n) terhadap bias dan ragam penduga
4. Lakukan simulasi untuk mengidentifikasi efek dari keberadaan kontaminasi outlier dalam data contoh terhadap sifat bias dan ragam penduga

Note: Simulasi dilakukan dengan fungsi r_exp() yang membangkitkan contoh acak dengan metode inverse transform method, dimana contoh acak dibangkitkan dengan sebaran seragam kemudian ditransformasikan dengan invers fungsi CDF eksponensial.

## Bagian II
Selanjutnya, jika diasumsikan kedua parameter tidak diketahui, lakukan simulasi untuk mengidentifikasi apakah kedua penduga bersifat tak bias dan periksa perbandingan ragam keduanya. 
