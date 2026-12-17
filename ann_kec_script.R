library(sf)
library(spatstat)

## 1. BANTIMURUNG
# Masukkan path file .gpkg kecamatan Bantimurung
file_path <- "C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\TA NEW\\QGIS\\ann_new\\kec_gpkg\\kecamatan_Bantimurung.gpkg"

# Baca data spasial .gpkg
pt_kec <- st_read(file_path)

# Pastikan sistem koordinat (CRS) sudah UTM Zone 50S (EPSG: 32750) untuk Wilayah Maros
pt_kec <- st_transform(pt_kec, 32750)

# Mengidentifikasi koordinat titik dan menghitung jumlah faskesnya
coords <- st_coordinates(pt_kec)
n_pts <- nrow(pt_kec)

# Input luas wilayah kecamatan Bantimurung
luas_kec <- 151676000 

# Membuat bingkai wilayah (window) berdasarkan titik terluar dan objek point pattern (ppp)
win <- owin(range(coords[,1]), range(coords[,2]))
ppp_kec <- ppp(coords[,1], coords[,2], window = win)

# Perhitungan ANN, Z-Score, dan P-Value
nnd <- nndist(ppp_kec, k = 1)            # Hitung jarak ke tetangga terdekat (k=1)
d_o <- mean(nnd)                         # Jarak rata-rata observasi nyata
d_e <- 0.5 / sqrt(n_pts / luas_kec)      # Jarak harapan jika pola acak
ann <- d_o / d_e                         # Indeks Nearest Neighbor

# Menghitung Standard Error (SE) dan Z-score
se <- 0.26136 / sqrt(n_pts^2 / luas_kec)
z_score <- (d_o - d_e) / se

# Menghitung P-value (dua sisi)
p_value <- 2 * pnorm(-abs(z_score))

pola <- ifelse(p_value < 0.05 & ann < 1, "Mengelompok (Signifikan)",
               ifelse(p_value < 0.05 & ann > 1, "Menyebar (Signifikan)",
                      ifelse(p_value >= 0.05 & ann < 1, "Mengelompok (Tidak Signifikan)",
                             ifelse(p_value >= 0.05 & ann > 1, "Menyebar (Tidak Signifikan)", "Acak"))))

# Menampilkan hasil akhirnya dalam bentuk tabel ringkas
hasil_kecamatan <- data.frame(
  Kecamatan = "Bantimurung",            
  Jumlah_Faskes = n_pts,
  Observed_Mean_Dist = d_o, 
  Expected_Mean_Dist = d_e,
  NNI = ann, 
  Z_Score = z_score,
  P_Value = p_value,
  pola = pola
  
)
print(hasil_kecamatan)

## 2. BONTOA
# Masukkan path file .gpkg kecamatan 
file_path <- "C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\TA NEW\\QGIS\\ann_new\\kec_gpkg\\kecamatan_Bontoa.gpkg"

# Baca data spasial .gpkg
pt_kec <- st_read(file_path)

# Pastikan sistem koordinat (CRS) sudah UTM Zone 50S (EPSG: 32750) untuk Wilayah Maros
pt_kec <- st_transform(pt_kec, 32750)

# Mengidentifikasi koordinat titik dan menghitung jumlah faskesnya
coords <- st_coordinates(pt_kec)
n_pts <- nrow(pt_kec)

# Input luas wilayah Bontoa
luas_kec <- 64134710

# Membuat bingkai wilayah (window) berdasarkan titik terluar dan objek point pattern (ppp)
win <- owin(range(coords[,1]), range(coords[,2]))
ppp_kec <- ppp(coords[,1], coords[,2], window = win)

# Perhitungan ANN, Z-Score, dan P-Value
nnd <- nndist(ppp_kec, k = 1)            # Hitung jarak ke tetangga terdekat (k=1)
d_o <- mean(nnd)                         # Jarak rata-rata observasi nyata
d_e <- 0.5 / sqrt(n_pts / luas_kec)      # Jarak harapan jika pola acak
ann <- d_o / d_e                         # Indeks Nearest Neighbor

# Menghitung Standard Error (SE) dan Z-score
se <- 0.26136 / sqrt(n_pts^2 / luas_kec)
z_score <- (d_o - d_e) / se

# Menghitung P-value 
p_value <- 2 * pnorm(-abs(z_score))

pola <- ifelse(p_value < 0.05 & ann < 1, "Mengelompok (Signifikan)",
               ifelse(p_value < 0.05 & ann > 1, "Menyebar (Signifikan)",
                      ifelse(p_value >= 0.05 & ann < 1, "Mengelompok (Tidak Signifikan)",
                             ifelse(p_value >= 0.05 & ann > 1, "Menyebar (Tidak Signifikan)", "Acak"))))

# Menampilkan hasil akhirnya dalam bentuk tabel ringkas
hasil_kecamatan <- data.frame(
  Kecamatan = "Bontoa",                 
  Jumlah_Faskes = n_pts,
  Observed_Mean_Dist = d_o, 
  Expected_Mean_Dist = d_e, 
  NNI = ann, 
  Z_Score = z_score,
  P_Value = p_value,
  pola = pola
  
)
print(hasil_kecamatan)

## 3. CAMBA
# Masukkan path file .gpkg kecamatan Camba
file_path <- "C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\TA NEW\\QGIS\\ann_new\\kec_gpkg\\kecamatan_Camba.gpkg"

# Baca data spasial .gpkg
pt_kec <- st_read(file_path)

# Pastikan sistem koordinat (CRS) sudah UTM Zone 50S (EPSG: 32750) untuk Wilayah Maros
pt_kec <- st_transform(pt_kec, 32750)

# Mengidentifikasi koordinat titik dan menghitung jumlah faskesnya
coords <- st_coordinates(pt_kec)
n_pts <- nrow(pt_kec)

# Input luas wilayah Camba
luas_kec <- 121927683

# Membuat bingkai wilayah (window) berdasarkan titik terluar dan objek point pattern (ppp)
win <- owin(range(coords[,1]), range(coords[,2]))
ppp_kec <- ppp(coords[,1], coords[,2], window = win)

# Perhitungan ANN, Z-Score, dan P-Value
nnd <- nndist(ppp_kec, k = 1)            # Hitung jarak ke tetangga terdekat (k=1)
d_o <- mean(nnd)                         # Jarak rata-rata observasi nyata
d_e <- 0.5 / sqrt(n_pts / luas_kec)      # Jarak harapan jika pola acak
ann <- d_o / d_e                         # Indeks Nearest Neighbor

# Menghitung Standard Error (SE) dan Z-score
se <- 0.26136 / sqrt(n_pts^2 / luas_kec)
z_score <- (d_o - d_e) / se

# Menghitung P-value 
p_value <- 2 * pnorm(-abs(z_score))

pola <- ifelse(p_value < 0.05 & ann < 1, "Mengelompok (Signifikan)",
               ifelse(p_value < 0.05 & ann > 1, "Menyebar (Signifikan)",
                      ifelse(p_value >= 0.05 & ann < 1, "Mengelompok (Tidak Signifikan)",
                             ifelse(p_value >= 0.05 & ann > 1, "Menyebar (Tidak Signifikan)", "Acak"))))

# Menampilkan hasil akhirnya dalam bentuk tabel ringkas
hasil_kecamatan <- data.frame(
  Kecamatan = "Camba",                 
  Jumlah_Faskes = n_pts,
  Observed_Mean_Dist = d_o, 
  Expected_Mean_Dist = d_e, 
  NNI = ann, 
  Z_Score = z_score,
  P_Value = p_value,
  pola = pola
  
)
print(hasil_kecamatan)

## 4. CENRANA
# Masukkan path file .gpkg kecamatan Cenrana
file_path <- "C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\TA NEW\\QGIS\\ann_new\\kec_gpkg\\kecamatan_Cenrana.gpkg"

# Baca data spasial .gpkg
pt_kec <- st_read(file_path)

# Pastikan sistem koordinat (CRS) sudah UTM Zone 50S (EPSG: 32750) untuk Wilayah Maros
pt_kec <- st_transform(pt_kec, 32750)

# Mengidentifikasi koordinat titik dan menghitung jumlah faskesnya
coords <- st_coordinates(pt_kec)
n_pts <- nrow(pt_kec)

# Input luas wilayah Kec. Cenrana
luas_kec <- 208409741 

# Membuat bingkai wilayah (window) berdasarkan titik terluar dan objek point pattern (ppp)
win <- owin(range(coords[,1]), range(coords[,2]))
ppp_kec <- ppp(coords[,1], coords[,2], window = win)

# Perhitungan ANN, Z-Score, dan P-Value
nnd <- nndist(ppp_kec, k = 1)            # Hitung jarak ke tetangga terdekat (k=1)
d_o <- mean(nnd)                         # Jarak rata-rata observasi nyata
d_e <- 0.5 / sqrt(n_pts / luas_kec)      # Jarak harapan jika pola acak
ann <- d_o / d_e                         # Indeks Nearest Neighbor

# Menghitung Standard Error (SE) dan Z-score
se <- 0.26136 / sqrt(n_pts^2 / luas_kec)
z_score <- (d_o - d_e) / se

# Menghitung P-value 
p_value <- 2 * pnorm(-abs(z_score))

pola <- ifelse(p_value < 0.05 & ann < 1, "Mengelompok (Signifikan)",
               ifelse(p_value < 0.05 & ann > 1, "Menyebar (Signifikan)",
                      ifelse(p_value >= 0.05 & ann < 1, "Mengelompok (Tidak Signifikan)",
                             ifelse(p_value >= 0.05 & ann > 1, "Menyebar (Tidak Signifikan)", "Acak"))))

# Menampilkan hasil akhirnya dalam bentuk tabel ringkas
hasil_kecamatan <- data.frame(
  Kecamatan = "Cenrana",                 
  Jumlah_Faskes = n_pts,
  Observed_Mean_Dist = d_o, 
  Expected_Mean_Dist = d_e, 
  NNI = ann, 
  Z_Score = z_score,
  P_Value = p_value,
  pola = pola
  
)
print(hasil_kecamatan)

## 5. LAU
# Masukkan path file .gpkg kecamatan Lau
file_path <- "C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\TA NEW\\QGIS\\ann_new\\kec_gpkg\\kecamatan_Lau.gpkg"

# Baca data spasial .gpkg
pt_kec <- st_read(file_path)

# Pastikan sistem koordinat (CRS) sudah UTM Zone 50S (EPSG: 32750) untuk Wilayah Maros
pt_kec <- st_transform(pt_kec, 32750)

# Mengidentifikasi koordinat titik dan menghitung jumlah faskesnya
coords <- st_coordinates(pt_kec)
n_pts <- nrow(pt_kec)

# Input luas wilayah Kec. Lau
luas_kec <- 41710908 

# Membuat bingkai wilayah (window) berdasarkan titik terluar dan objek point pattern (ppp)
win <- owin(range(coords[,1]), range(coords[,2]))
ppp_kec <- ppp(coords[,1], coords[,2], window = win)

# Perhitungan ANN, Z-Score, dan P-Value
nnd <- nndist(ppp_kec, k = 1)            # Hitung jarak ke tetangga terdekat (k=1)
d_o <- mean(nnd)                         # Jarak rata-rata observasi nyata
d_e <- 0.5 / sqrt(n_pts / luas_kec)      # Jarak harapan jika pola acak
ann <- d_o / d_e                         # Indeks Nearest Neighbor

# Menghitung Standard Error (SE) dan Z-score
se <- 0.26136 / sqrt(n_pts^2 / luas_kec)
z_score <- (d_o - d_e) / se

# Menghitung P-value (dua sisi)
p_value <- 2 * pnorm(-abs(z_score))

pola <- ifelse(p_value < 0.05 & ann < 1, "Mengelompok (Signifikan)",
               ifelse(p_value < 0.05 & ann > 1, "Menyebar (Signifikan)",
                      ifelse(p_value >= 0.05 & ann < 1, "Mengelompok (Tidak Signifikan)",
                             ifelse(p_value >= 0.05 & ann > 1, "Menyebar (Tidak Signifikan)", "Acak"))))

# Menampilkan hasil akhirnya dalam bentuk tabel ringkas
hasil_kecamatan <- data.frame(
  Kecamatan = "Lau",                 
  Jumlah_Faskes = n_pts,
  Observed_Mean_Dist = d_o,
  Expected_Mean_Dist = d_e,
  NNI = ann,
  Z_Score = z_score,
  P_Value = p_value,
  pola = pola
  
)
print(hasil_kecamatan)

## 6. MALLAWA
# Masukkan path file .gpkg kecamatan Kec. Mallawa
file_path <- "C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\TA NEW\\QGIS\\ann_new\\kec_gpkg\\kecamatan_Mallawa.gpkg"

# Baca data spasial .gpkg
pt_kec <- st_read(file_path)

# Pastikan sistem koordinat (CRS) sudah UTM Zone 50S (EPSG: 32750) untuk Wilayah Maros
pt_kec <- st_transform(pt_kec, 32750)

# Mengidentifikasi koordinat titik dan hitung jumlah faskesnya
coords <- st_coordinates(pt_kec)
n_pts <- nrow(pt_kec)

# Input luas wilayah Mallawa
luas_kec <- 231036985 

# Membuat bingkai wilayah (window) berdasarkan titik terluar dan objek point pattern (ppp)
win <- owin(range(coords[,1]), range(coords[,2]))
ppp_kec <- ppp(coords[,1], coords[,2], window = win)

# Perhitungan ANN, Z-Score, dan P-Value
nnd <- nndist(ppp_kec, k = 1)            # Hitung jarak ke tetangga terdekat (k=1)
d_o <- mean(nnd)                         # Jarak rata-rata observasi nyata
d_e <- 0.5 / sqrt(n_pts / luas_kec)      # Jarak harapan  jika pola acak
ann <- d_o / d_e                         # Indeks Nearest Neighbor

# Menghitung Standard Error (SE) dan Z-score
se <- 0.26136 / sqrt(n_pts^2 / luas_kec)
z_score <- (d_o - d_e) / se

# Menghitung P-value (dua sisi)
p_value <- 2 * pnorm(-abs(z_score))

pola <- ifelse(p_value < 0.05 & ann < 1, "Mengelompok (Signifikan)",
               ifelse(p_value < 0.05 & ann > 1, "Menyebar (Signifikan)",
                      ifelse(p_value >= 0.05 & ann < 1, "Mengelompok (Tidak Signifikan)",
                             ifelse(p_value >= 0.05 & ann > 1, "Menyebar (Tidak Signifikan)", "Acak"))))

# Menampilkan hasil akhirnya dalam bentuk tabel ringkas
hasil_kecamatan <- data.frame(
  Kecamatan = "Mallawa",                 
  Jumlah_Faskes = n_pts,
  Observed_Mean_Dist = d_o, 
  Expected_Mean_Dist = d_e, 
  NNI = ann, #nni_val,
  Z_Score = z_score,
  P_Value = p_value,
  pola = pola
  
)

print(hasil_kecamatan)

## 7. MANDAI
# Masukkan path file .gpkg kecamatan
file_path <- "C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\TA NEW\\QGIS\\ann_new\\kec_gpkg\\kecamatan_Mandai.gpkg"

# Baca data spasial .gpkg
pt_kec <- st_read(file_path)

# Pastikan sistem koordinat (CRS) sudah UTM Zone 50S (EPSG: 32750) untuk Wilayah Maros
pt_kec <- st_transform(pt_kec, 32750)

# Mengidentifikasi koordinat titik dan hitung jumlah faskesnya
coords <- st_coordinates(pt_kec)
n_pts <- nrow(pt_kec)

# Input luas wilayah Mandai
luas_kec <- 38141834 

# Buat bingkai wilayah (window) berdasarkan titik terluar dan objek point pattern (ppp)
win <- owin(range(coords[,1]), range(coords[,2]))
ppp_kec <- ppp(coords[,1], coords[,2], window = win)

# Perhitungan ANN, Z-Score, dan P-Value
nnd <- nndist(ppp_kec, k = 1)            # Hitung jarak ke tetangga terdekat (k=1)
d_o <- mean(nnd)                         # Jarak rata-rata observasi nyata
d_e <- 0.5 / sqrt(n_pts / luas_kec)      # Jarak harapan jika pola acak
ann <- d_o / d_e                         # Indeks Nearest Neighbor

# Menghitung Standard Error (SE) dan Z-score
se <- 0.26136 / sqrt(n_pts^2 / luas_kec)
z_score <- (d_o - d_e) / se

# Menghitung P-value (dua sisi)
p_value <- 2 * pnorm(-abs(z_score))

pola <- ifelse(p_value < 0.05 & ann < 1, "Mengelompok (Signifikan)",
               ifelse(p_value < 0.05 & ann > 1, "Menyebar (Signifikan)",
                      ifelse(p_value >= 0.05 & ann < 1, "Mengelompok (Tidak Signifikan)",
                             ifelse(p_value >= 0.05 & ann > 1, "Menyebar (Tidak Signifikan)", "Acak"))))

# Menampilkan hasil akhirnya dalam bentuk tabel ringkas
hasil_kecamatan <- data.frame(
  Kecamatan = "Mandai",               
  Observed_Mean_Dist = d_o,
  Expected_Mean_Dist = d_e,
  NNI = ann, 
  Z_Score = z_score,
  P_Value = p_value,
  pola = pola
  
)
print(hasil_kecamatan)

## 8. MAROS BARU
# Masukkan path file .gpkg Kecamatan Maros Baru
file_path <- "C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\TA NEW\\QGIS\\ann_new\\kec_gpkg\\kecamatan_Maros Baru.gpkg"

# Baca data spasial .gpkg
pt_kec <- st_read(file_path)

# Pastikan sistem koordinat (CRS) sudah UTM Zone 50S (EPSG: 32750) untuk Wilayah Maros
pt_kec <- st_transform(pt_kec, 32750)

# Mengidentifikasi koordinat titik dan hitung jumlah faskesnya
coords <- st_coordinates(pt_kec)
n_pts <- nrow(pt_kec)

# Input luas wilayah Maros Baru
luas_kec <- 39603781 

# Buat bingkai wilayah (window) berdasarkan titik terluar dan objek point pattern (ppp)
win <- owin(range(coords[,1]), range(coords[,2]))
ppp_kec <- ppp(coords[,1], coords[,2], window = win)

# Perhitungan ANN, Z-Score, dan P-Value
nnd <- nndist(ppp_kec, k = 1)            # Hitung jarak ke tetangga terdekat (k=1)
d_o <- mean(nnd)                         # Jarak rata-rata observasi nyata
d_e <- 0.5 / sqrt(n_pts / luas_kec)      # Jarak harapan jika pola acak
ann <- d_o / d_e                         # Indeks Nearest Neighbor

# Menghitung Standard Error (SE) dan Z-score
se <- 0.26136 / sqrt(n_pts^2 / luas_kec)
z_score <- (d_o - d_e) / se

# Menghitung P-value (dua sisi)
p_value <- 2 * pnorm(-abs(z_score))

pola <- ifelse(p_value < 0.05 & ann < 1, "Mengelompok (Signifikan)",
               ifelse(p_value < 0.05 & ann > 1, "Menyebar (Signifikan)",
                      ifelse(p_value >= 0.05 & ann < 1, "Mengelompok (Tidak Signifikan)",
                             ifelse(p_value >= 0.05 & ann > 1, "Menyebar (Tidak Signifikan)", "Acak"))))

# Menampilkan hasil akhirnya dalam bentuk tabel ringkas
hasil_kecamatan <- data.frame(
  Kecamatan = "Maros Baru",
  Jumlah_Faskes = n_pts,
  Observed_Mean_Dist = d_o, 
  Expected_Mean_Dist = d_e, 
  NNI = ann, 
  Z_Score = z_score,
  P_Value = p_value,
  pola = pola
  
)
print(hasil_kecamatan)

## 9. MARUSU
# Masukkan path file .gpkg kecamatan Marusu
file_path <- "C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\TA NEW\\QGIS\\ann_new\\kec_gpkg\\kecamatan_Marusu.gpkg"

# Baca data spasial .gpkg
pt_kec <- st_read(file_path)

# Pastikan sistem koordinat (CRS) sudah UTM Zone 50S (EPSG: 32750) untuk Wilayah Maros
pt_kec <- st_transform(pt_kec, 32750)

# Mengidentifikasi koordinat titik dan menghitung jumlah faskesnya
coords <- st_coordinates(pt_kec)
n_pts <- nrow(pt_kec)

# Input luas wilayah
luas_kec <- 48670001

# Buat bingkai wilayah (window) berdasarkan titik terluar dan objek point pattern (ppp)
win <- owin(range(coords[,1]), range(coords[,2]))
ppp_kec <- ppp(coords[,1], coords[,2], window = win)

# Perhitungan ANN, Z-Score, dan P-Value
nnd <- nndist(ppp_kec, k = 1)            # Hitung jarak ke tetangga terdekat (k=1)
d_o <- mean(nnd)                         # Jarak rata-rata observasi nyata
d_e <- 0.5 / sqrt(n_pts / luas_kec)      # Jarak harapan jika pola acak
ann <- d_o / d_e                         # Indeks Nearest Neighbor

# Menghitung Standard Error (SE) dan Z-score
se <- 0.26136 / sqrt(n_pts^2 / luas_kec)
z_score <- (d_o - d_e) / se

# Menghitung P-value (dua sisi)
p_value <- 2 * pnorm(-abs(z_score))

pola <- ifelse(p_value < 0.05 & ann < 1, "Mengelompok (Signifikan)",
               ifelse(p_value < 0.05 & ann > 1, "Menyebar (Signifikan)",
                      ifelse(p_value >= 0.05 & ann < 1, "Mengelompok (Tidak Signifikan)",
                             ifelse(p_value >= 0.05 & ann > 1, "Menyebar (Tidak Signifikan)", "Acak"))))

# Menampilkan hasil akhirnya dalam bentuk tabel ringkas
hasil_kecamatan <- data.frame(
  Kecamatan = "Marusu",                
  Jumlah_Faskes = n_pts,
  Observed_Mean_Dist = d_o,
  Expected_Mean_Dist = d_e,
  NNI = ann, 
  Z_Score = z_score,
  P_Value = p_value,
  pola = pola
  
)
print(hasil_kecamatan)

## 10. MONCONGLOE
# Masukkan path file .gpkg kecamatan Moncongloe
file_path <- "C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\TA NEW\\QGIS\\ann_new\\kec_gpkg\\kecamatan_Moncongloe.gpkg"

# Baca data spasial .gpkg
pt_kec <- st_read(file_path)

# Pastikan sistem koordinat (CRS) sudah UTM Zone 50S (EPSG: 32750) untuk Wilayah Maros
pt_kec <- st_transform(pt_kec, 32750)

# Mengidentifikasi koordinat titik dan hitung jumlah faskesnya
coords <- st_coordinates(pt_kec)
n_pts <- nrow(pt_kec)

# Input luas wilayah Mocongloe
luas_kec <- 38234711 

# Buat bingkai wilayah (window) berdasarkan titik terluar dan objek point pattern (ppp)
win <- owin(range(coords[,1]), range(coords[,2]))
ppp_kec <- ppp(coords[,1], coords[,2], window = win)

# Perhitungan ANN, Z-Score, dan P-Value
nnd <- nndist(ppp_kec, k = 1)            # Hitung jarak ke tetangga terdekat (k=1)
d_o <- mean(nnd)                         # Jarak rata-rata observasi nyata
d_e <- 0.5 / sqrt(n_pts / luas_kec)      # Jarak jika pola acak
ann <- d_o / d_e                         # Indeks Nearest Neighbor

# Menghitung Standard Error (SE) dan Z-score
se <- 0.26136 / sqrt(n_pts^2 / luas_kec)
z_score <- (d_o - d_e) / se

# Menghitung P-value 
p_value <- 2 * pnorm(-abs(z_score))

pola <- ifelse(p_value < 0.05 & ann < 1, "Mengelompok (Signifikan)",
               ifelse(p_value < 0.05 & ann > 1, "Menyebar (Signifikan)",
                      ifelse(p_value >= 0.05 & ann < 1, "Mengelompok (Tidak Signifikan)",
                             ifelse(p_value >= 0.05 & ann > 1, "Menyebar (Tidak Signifikan)", "Acak"))))

# Menampilkan hasil akhirnya dalam bentuk tabel ringkas
hasil_kecamatan <- data.frame(
  Kecamatan = "Moncongloe",                 
  Jumlah_Faskes = n_pts,
  Observed_Mean_Dist = d_o, 
  Expected_Mean_Dist = d_e, 
  NNI = ann, 
  Z_Score = z_score,
  P_Value = p_value,
  pola = pola
  
)
print(hasil_kecamatan)

## 11. SIMBANG
# Masukkan path file .gpkg kecamatan Simbang
file_path <- "C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\TA NEW\\QGIS\\ann_new\\kec_gpkg\\kecamatan_Simbang.gpkg"

# Baca data spasial .gpkg
pt_kec <- st_read(file_path)

# Pastikan sistem koordinat (CRS) sudah UTM Zone 50S (EPSG: 32750) untuk Wilayah Maros
pt_kec <- st_transform(pt_kec, 32750)

# Mengidentifikasi koordinat titik dan menghitung jumlah faskesnya
coords <- st_coordinates(pt_kec)
n_pts <- nrow(pt_kec)

# Input luas wilayah Simbang
luas_kec <- 101433475

# Buat bingkai wilayah (window) berdasarkan titik terluar dan objek point pattern (ppp)
win <- owin(range(coords[,1]), range(coords[,2]))
ppp_kec <- ppp(coords[,1], coords[,2], window = win)


# Perhitungan  ANN, Z-Score, dan P-Value
nnd <- nndist(ppp_kec, k = 1)            # Hitung jarak ke tetangga terdekat (k=1)
d_o <- mean(nnd)                         # Jarak rata-rata observasi nyata
d_e <- 0.5 / sqrt(n_pts / luas_kec)      # Jarak harapan jika pola acak
ann <- d_o / d_e                         # Indeks Nearest Neighbor

# Menghitung Standard Error (SE) dan Z-score
se <- 0.26136 / sqrt(n_pts^2 / luas_kec)
z_score <- (d_o - d_e) / se

# Menghitung P-value 
p_value <- 2 * pnorm(-abs(z_score))

pola <- ifelse(p_value < 0.05 & ann < 1, "Mengelompok (Signifikan)",
               ifelse(p_value < 0.05 & ann > 1, "Menyebar (Signifikan)",
                      ifelse(p_value >= 0.05 & ann < 1, "Mengelompok (Tidak Signifikan)",
                             ifelse(p_value >= 0.05 & ann > 1, "Menyebar (Tidak Signifikan)", "Acak"))))

#Menampilkan hasil akhirnya dalam bentuk tabel ringkas
hasil_kecamatan <- data.frame(
  Kecamatan = "Simbang",                
  Jumlah_Faskes = n_pts,
  Observed_Mean_Dist = d_o, 
  Expected_Mean_Dist = d_e, 
  NNI = ann,
  Z_Score = z_score,
  P_Value = p_value,
  pola = pola
  
)

print(hasil_kecamatan)

## 12. TANRALILI
# Masukkan path file .gpkg kecamatan
file_path <- "C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\TA NEW\\QGIS\\ann_new\\kec_gpkg\\kecamatan_Tanralili.gpkg"

# Baca data spasial .gpkg
pt_kec <- st_read(file_path)

# Pastikan sistem koordinat (CRS) sudah UTM Zone 50S (EPSG: 32750) untuk Wilayah Maros
pt_kec <- st_transform(pt_kec, 32750)

# Mengidentifikasi koordinat titik dan menghitung jumlah faskesnya
coords <- st_coordinates(pt_kec)
n_pts <- nrow(pt_kec)

# Input luas wilayah Simbang
luas_kec <- 77129978

# Buat bingkai wilayah (window) berdasarkan titik terluar dan objek point pattern (ppp)
win <- owin(range(coords[,1]), range(coords[,2]))
ppp_kec <- ppp(coords[,1], coords[,2], window = win)

# Perhitungan  ANN, Z-Score, dan P-Value
nnd <- nndist(ppp_kec, k = 1)            # Hitung jarak ke tetangga terdekat (k=1)
d_o <- mean(nnd)                         # Jarak rata-rata observasi nyata
d_e <- 0.5 / sqrt(n_pts / luas_kec)      # Jarak harapan jika pola acak
ann <- d_o / d_e                         # Indeks Nearest Neighbor

# Menghitung Standard Error (SE) dan Z-score
se <- 0.26136 / sqrt(n_pts^2 / luas_kec)
z_score <- (d_o - d_e) / se

# Menghitung P-value (dua sisi)
p_value <- 2 * pnorm(-abs(z_score))

pola <- ifelse(p_value < 0.05 & ann < 1, "Mengelompok (Signifikan)",
               ifelse(p_value < 0.05 & ann > 1, "Menyebar (Signifikan)",
                      ifelse(p_value >= 0.05 & ann < 1, "Mengelompok (Tidak Signifikan)",
                             ifelse(p_value >= 0.05 & ann > 1, "Menyebar (Tidak Signifikan)", "Acak"))))

# Menampilkan hasil akhirnya dalam bentuk tabel ringkas
hasil_kecamatan <- data.frame(
  Kecamatan = "Tanralili",                
  Jumlah_Faskes = n_pts,
  Observed_Mean_Dist = d_o, 
  Expected_Mean_Dist = d_e, 
  NNI = ann,
  Z_Score = z_score,
  P_Value = p_value,
  pola = pola
  
)
print(hasil_kecamatan)

## 13. TOMPOBULU
# Masukkan path file .gpkg kecamatan Tompobulu 
file_path <- "C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\TA NEW\\QGIS\\ann_new\\kec_gpkg\\kecamatan_Tompobulu.gpkg"

# Baca data spasial .gpkg
pt_kec <- st_read(file_path)

# Pastikan sistem koordinat (CRS) sudah UTM Zone 50S (EPSG: 32750) untuk Wilayah Maros
pt_kec <- st_transform(pt_kec, 32750)

# Mengidentifikasi koordinat titik dan menghitung jumlah faskesnya
coords <- st_coordinates(pt_kec)
n_pts <- nrow(pt_kec)

# Input luas wilayah Tompobulu
luas_kec <- 259753560 

# Buat bingkai wilayah (window) berdasarkan titik terluar dan objek point pattern (ppp)
win <- owin(range(coords[,1]), range(coords[,2]))
ppp_kec <- ppp(coords[,1], coords[,2], window = win)

# Perhitungan ANN, Z-Score, dan P-Value
nnd <- nndist(ppp_kec, k = 1)            # Hitung jarak ke tetangga terdekat (k=1)
d_o <- mean(nnd)                         # Jarak rata-rata observasi nyata
d_e <- 0.5 / sqrt(n_pts / luas_kec)      # Jarak harapan jika pola acak
ann <- d_o / d_e                         # Indeks Nearest Neighbor

# Menghitung Standard Error (SE) dan Z-score
se <- 0.26136 / sqrt(n_pts^2 / luas_kec)
z_score <- (d_o - d_e) / se

# Menghitung P-value (dua sisi)
p_value <- 2 * pnorm(-abs(z_score))

pola <- ifelse(p_value < 0.05 & ann < 1, "Mengelompok (Signifikan)",
               ifelse(p_value < 0.05 & ann > 1, "Menyebar (Signifikan)",
                      ifelse(p_value >= 0.05 & ann < 1, "Mengelompok (Tidak Signifikan)",
                             ifelse(p_value >= 0.05 & ann > 1, "Menyebar (Tidak Signifikan)", "Acak"))))

# Menampilkan hasil akhirnya dalam bentuk tabel ringkas
hasil_kecamatan <- data.frame(
  Kecamatan = "Tompobulu",                 
  Jumlah_Faskes = n_pts,
  Observed_Mean_Dist = d_o, 
  Expected_Mean_Dist = d_e, 
  NNI = ann,
  Z_Score = z_score,
  P_Value = p_value,
  pola = pola
  
)

print(hasil_kecamatan)

## 14. TURIKALE
# Masukkan path file .gpkg kecamatan Turikale
file_path <- "C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\TA NEW\\QGIS\\ann_new\\kec_gpkg\\kecamatan_Turikale.gpkg"

# Baca data spasial .gpkg
pt_kec <- st_read(file_path)

# Pastikan sistem koordinat (CRS) sudah UTM Zone 50S (EPSG: 32750) untuk Wilayah Maros
pt_kec <- st_transform(pt_kec, 32750)

# Mengidentifikasi koordinat titik dan menghitung jumlah faskesnya
coords <- st_coordinates(pt_kec)
n_pts <- nrow(pt_kec)

# Input luas wilayah Turikale
luas_kec <- 23201953

# Buat bingkai wilayah (window) berdasarkan titik terluar dan objek point pattern (ppp)
win <- owin(range(coords[,1]), range(coords[,2]))
ppp_kec <- ppp(coords[,1], coords[,2], window = win)

# Perhitungan ANN, Z-Score, dan P-Value
nnd <- nndist(ppp_kec, k = 1)            # Hitung jarak ke tetangga terdekat (k=1)
d_o <- mean(nnd)                         # Jarak rata-rata observasi nyata
d_e <- 0.5 / sqrt(n_pts / luas_kec)      # Jarak harapan jika pola acak
ann <- d_o / d_e                         # Indeks Nearest Neighbor

# Menghitung Standard Error (SE) dan Z-score
se <- 0.26136 / sqrt(n_pts^2 / luas_kec)
z_score <- (d_o - d_e) / se

# Menghitung P-value (dua sisi)
p_value <- 2 * pnorm(-abs(z_score))

pola <- ifelse(p_value < 0.05 & ann < 1, "Mengelompok (Signifikan)",
               ifelse(p_value < 0.05 & ann > 1, "Menyebar (Signifikan)",
                      ifelse(p_value >= 0.05 & ann < 1, "Mengelompok (Tidak Signifikan)",
                             ifelse(p_value >= 0.05 & ann > 1, "Menyebar (Tidak Signifikan)", "Acak"))))

# Menampilkan hasil akhirnya dalam bentuk tabel ringkas
hasil_kecamatan <- data.frame(
  Kecamatan = "Turikale",                 
  Jumlah_Faskes = n_pts,
  Observed_Mean_Dist = d_o, 
  Expected_Mean_Dist = d_e, 
  NNI = ann,
  Z_Score = z_score,
  P_Value = p_value,
  pola = pola
  
)
print(hasil_kecamatan)

