#PREPARANDO O AMBIENTE

# Pacotes  
library(terra)   # operações espaciais (vetor e raster)
library(geobr)   # obter shapes do Brasil (municípios/estados/biomas)
# Opcionalmente, use 'geodata' para baixar WorldClim como SpatRaster
# (apenas aquisição — as análises serão com terra)
if (!requireNamespace("geodata", quietly = TRUE)) {
  message("Pacote 'geodata' não encontrado. Instale com install.packages('geodata') para baixar WorldClim.")
}
# Diretórios
dir.create("data", showWarnings = FALSE)
dir.create("data/shapes", recursive = TRUE, showWarnings = FALSE)
dir.create("data/rasters", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/figuras", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/dados", recursive = TRUE, showWarnings = FALSE)
install.packages("terra")


#CARREGANDO OS DADOS

# 2.1) Shapes via geobr (dados vetoriais)
# Estado da Bahia
bahia <- geobr::read_state(code_state = "BA", year = 2020, simplified = TRUE)
bahia_v <- vect(bahia)  # converter para SpatVector

# Shape de um municipio da caatinga via geobr - definindo area de estudo 
itiuba <- geobr::read_municipality(code_muni = 2917003, year = 2020, simplified = TRUE)
itiuba_v <- vect(itiuba)

# Reprojetando para WGS84

bahia_v_wgs84 <- project(bahia_v, "EPSG:4326")
crs(bahia_v_wgs84)
itiuba_v_wgs84 <- project(itiuba_v, "EPSG:4326")
crs(itiuba_v_wgs84)

# Reprojetar raster: alinhar temperatura com projeção WSG84
crs_wgs84 <- "EPSG:4326" # Definir CRS WGS84 
wc_tavg_u <- project(wc_tavg, crs_wgs84, method = "bilinear")
crs(bahia_v)
crs(itiuba_v)

# Plotando o grafico
plot(bahia_v, col = "orange")
plot(itiuba_v, add = TRUE, col = "darkgreen")

#RASTER DE TEMPERATURA MEDIA#

# 2.2) Raster WorldClim (12 bandas de temperatura média mensal)
# Requer o pacote 'geodata' para download (gera SpatRaster já no formato do terra) - SpatRaster é o tipo de objeto usado para representar rasters (imagens ou grids espaciais)
if (requireNamespace("geodata", quietly = TRUE)) {
  wc_tavg <- geodata::worldclim_global(var = "tavg", res = 10, path = "data/rasters")
  # 'wc_tavg' é multibanda (12 camadas: meses)
  wc_tavg
} else {
  # fallback: gerar um raster sintético para fins didáticos (se geodata não estiver disponível)
  set.seed(42)
  wc_tavg <- rast(ext( -41, -37, -16, -13), resolution = 0.01, crs = "EPSG:4674") # WGS84 / SIRGAS 2000
  wc_tavg <- c(wc_tavg, wc_tavg, wc_tavg, wc_tavg, wc_tavg, wc_tavg, wc_tavg, wc_tavg, wc_tavg, wc_tavg, wc_tavg, wc_tavg) # 12 bandas
  names(wc_tavg) <- paste0("tavg_", 1:nlyr(wc_tavg))
  values(wc_tavg) <- runif(ncell(wc_tavg) * nlyr(wc_tavg), min = 18, max = 28)
  wc_tavg
}

#A partir do if - se a condicao entre parenteses for TRUE, execute o bloco em codigo que vem em {}# 
#RequireNamespace - verifica se um pacote esta instalado, sem carrega-lo diretamente / quietly - suprime mensagens de carregamentos e avisos desnecessários. Se o pacote estiver instalado, ele retorna true e executa a proxima condicao / criando um objeto wc_tavg: geodata::worldclim_global() → função do pacote geodata que baixa dados do WorldClim global / var - variavel de interesse = temp media, res = resoluçao de 10 mnts, path = pasta onde os arquivos serao salvos / wc_tavg: salva o objeto de acordo com a config # 

#Else - plano B: criando um raster sintetico 

# RECORTAR E MASCARAR O RASTER PELA AREA DO MUNICIPIO 

# Recortar pela extensão do municipio 
wc_crop_mun <- crop(wc_tavg_u, itiuba_v_wgs84)
# Mask: manter somente os pixels dentro do polígono
wc_mask <- mask(wc_crop_mun, itiuba_v_wgs84)
wc_mask
plot(wc_crop_mun)
plot(wc_mask)

# CRIAR AMOSTRAS E AREAS DE INFLUENCIA 

# Gerar pontos de amostragem aleatórios dentro do município (como se fossem parcelas de campo
num_pontos_amostra <- 20 #definindo n de pontos#

#gerando pontos com spatsample
pontos_amostragem <- spatSample(itiuba_v_wgs84, size = num_pontos_amostra, method = "random")
pontos_amostragem

# CRIAR BUFFERS DE 1KM REPRESENTANDO A ÁREA DE INFLUENCIA DAS PARCELAS # 

# 1. Definir o CRS metros (UTM ZONA 24S - EPSG:32724) - Este CRS usa metros como unidade
crs_metros <- "EPSG:32724"

# 2. Reprojetar os pontos para metros - função project para reprojeção
pontos_m <- project(pontos_amostragem, crs_metros)

# 3. Criar buffers 1 km (1000 metros) - 'width' é dado na unidade do novo CRS (metros)
buffers1km <- buffer(pontos_m, width = 1000)

# 4. Reprojetar os buffers para o CRS original (WGS 84/EPSG:4326) - Facilita a extraçãO, pois o raster (wc_mask) está em WGS 84
buffers1km <- project(buffers1km, crs(wc_mask)) 

# 5. Plotando 

plot(itiuba_v_wgs84, col="grey90")
plot(buffers1km, add=TRUE, border="red")

# 6. Extrair e resumir informaçoes ecológicas
#Extrair: a função extract vai cruzar o raster wc_mask com os buffers e calcular valores para cada buffer, como a média

infoseco <- extract(x = wc_mask, y = buffers1km, fun = mean, na.rm = TRUE, ID = TRUE)
infoseco <- extract(x = wc_mask, y = buffers1km, fun = max, na.rm = TRUE, ID = TRUE)
infoseco <- extract(x = wc_mask, y = buffers1km, fun = min, na.rm = TRUE, ID = TRUE) 
# x = o raster contendo as informaçoes, y = as areas de bufferrs, fun = funçao de resumo, que nesse caso será a média, na.rm = ignorar as celulas sem valores, ID = manter ou nao a id do ponto/buffer # 

#renomeando colunas para juntar as informaçoes as infos ecologicas em um unico objeto, a função extract só aceita um fun por vez#
df_media <- infoseco <- extract(x = wc_mask, y = buffers1km, fun = mean, na.rm = TRUE, ID = TRUE)
df_max <- infoseco <- extract(x = wc_mask, y = buffers1km, fun = max, na.rm = TRUE, ID = TRUE)
df_min <- infoseco <- extract(x = wc_mask, y = buffers1km, fun = min, na.rm = TRUE, ID = TRUE) 

names(df_media)[-1] <- paste0(names(df_media)[-1], "_MEDIA")
names(df_max) [-1] <- paste0(names(df_max) [-1], "MAX")
names(df_min) [-1] <- paste0(names(df_min) [-1], "MIN")

# 1. Combina Média e Máximo - merge so combina dois data frames por vez
df_combinado_1 <- merge(df_media, df_max, by = "ID")
infoseco1.1 <- merge(df_combinado_1, df_min, by = "ID")

# Visualizar o resultado
head(infoseco1.1)

#CALCULAR A MEDIA ANUAL DA TEMPERATURA A PARTIR DAS 12 BANDAS# 
# Exemplo simples: anomalia = mês 1 - média anual
mean_annual <- app(wc_mask, fun = mean, na.rm = TRUE)
anom_m12 <- wc_mask[[1-12]] - mean_annual
plot(anom_m12, main="MED.ANUAL: 1-12")

#TEMPERATURA ANUAL DE CADA BUFFER
tempbffiso <- terra::extract(
  x = mean_annual,           
  y = buffers1km,       
  fun = mean,            
  na.rm = TRUE,          
  ID = TRUE
)

# Renomear a coluna do resultado para clareza
names(tempbffiso)[2] <- "TEMP_MEDIA_ANUAL"

# Visualizar o resultado
head(tempbffiso)

# Comparar a temperatura dentro dos buffers vs média do município todo 
# 1. Extrair o valor médio de 'mean_annual' (média das 12 bandas) usando o limite do município
tempmed_mun <- terra::extract(
  x = mean_annual,
  y = itiuba_v_wgs84, # Usar o shape do município como zona
  fun = mean,
  na.rm = TRUE
)
tempmed_itiuba <- tempmed_mun

