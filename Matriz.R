# ============================================================
# VISOR WEB INTERACTIVO DE LEVANTAMIENTO PREDIAL
# Elaborado por: Ing. Gorky Florez Castillo
# ============================================================

# 1. LIBRERIAS
# ============================================================

library(sf)
library(terra)
library(leaflet)
library(leaflet.extras)
library(htmlwidgets)
library(htmltools)
library(base64enc)
library(dplyr)

# ============================================================
# 2. RUTAS DE ARCHIVOS
# ============================================================

archivo_original <- "ORTO/ORTO_CLIP2.tif"
archivo_web      <- "ORTO/ORTO_CLIP2_WEB.tif"

Predio_General <- "SHP/Predio_General.shp"
Lote1 <- "SHP/Lote1.shp"
Lote2 <- "SHP/Lote2.shp"
Lote3 <- "SHP/Lote3.shp"

leer_poligono <- function(archivo) {
  x <- st_read(archivo, quiet = TRUE)
  x <- st_make_valid(x)
  x <- st_transform(x, 32719)
  return(x)
}

predio <- leer_poligono(Predio_General)
Lote1  <- leer_poligono(Lote1)
Lote2  <- leer_poligono(Lote2)
Lote3  <- leer_poligono(Lote3)

# ============================================================
# 4. CALCULO DE AREAS Y PERIMETROS
# ============================================================
preparar_lote <- function(x, nombre, color, prefijo) {
  st_sf(
    Nombre = nombre,Color = color,Prefijo = prefijo,
    Area_m2 = as.numeric(st_area(x)), Area_ha = as.numeric(st_area(x)) / 10000,
    Perimetro = as.numeric(st_length(st_boundary(x))),
    Plano = as.character(x$Plano),
    Mapa_PDF = as.character(x$Mapa_PDF),
    geometry = st_geometry(x))
}

Lote1 <- preparar_lote(Lote1, "Polígono 1", "#FF0000", "V")
Lote2 <- preparar_lote(Lote2, "Polígono 2", "#0066FF", "P")
Lote3 <- preparar_lote(Lote3, "Polígono 3", "#CC00FF", "Q")
lotes <- rbind(Lote1, Lote2, Lote3)

# ============================================================
# 5. GENERACION AUTOMATICA DE VERTICES Y LINDEROS
generar_elementos <- function(x) {
  puntos_lista <- list()
  lineas_lista <- list()
  k <- 1
  for (i in seq_len(nrow(x))) {
    partes <- st_cast(
      st_geometry(x[i, ]),
      "POLYGON")
    contador <- 1
    for (j in seq_along(partes)) {
      xy <- partes[[j]][[1]][, 1:2, drop = FALSE]
      if (all(xy[1, ] == xy[nrow(xy), ])) {
        xy <- xy[-nrow(xy), , drop = FALSE]
      }
      n <- nrow(xy)
      if (n < 3) next
      nombres <- paste0(
        x$Prefijo[i],
        contador + seq_len(n) - 1)
      puntos_lista[[k]] <- st_as_sf(
        data.frame(
          Predio = x$Nombre[i],
          Vertice = nombres,
          Color = x$Color[i],
          Este = xy[, 1],
          Norte = xy[, 2]),
        coords = c("Este", "Norte"),crs = 32719,remove = FALSE)
      lineas <- vector("list", n)
      distancia <- numeric(n)
      azimut <- numeric(n)
      azimut_inverso <- numeric(n)
      siguiente <- c(2:n, 1)
      for (m in seq_len(n)) {
        a <- xy[m, ]
        b <- xy[siguiente[m], ]
        dx <- b[1] - a[1]
        dy <- b[2] - a[2]
        distancia[m] <- sqrt(dx^2 + dy^2)
        azimut[m] <- (
          atan2(dx, dy) * 180 / pi + 360
        ) %% 360
        azimut_inverso[m] <- (
          azimut[m] + 180
        ) %% 360
        lineas[[m]] <- st_linestring(
          rbind(a, b)
        )
      }
      
      lineas_lista[[k]] <- st_sf(
        Predio = x$Nombre[i],
        Inicio = nombres,
        Final = nombres[siguiente],
        Distancia = distancia,
        Azimut = azimut,
        Azimut_inverso = azimut_inverso,
        Color = x$Color[i],
        geometry = st_sfc(
          lineas,
          crs = 32719
        )
      )
      contador <- contador + n
      k <- k + 1
    }
  }
  list(
    puntos = do.call(rbind, puntos_lista),
    lineas = do.call(rbind, lineas_lista)
  )
}

elementos <- generar_elementos(lotes)
vertices <- elementos$puntos
linderos <- elementos$lineas
centros <- st_point_on_surface(lotes)
centros_lineas <- st_sf( st_drop_geometry(linderos),geometry = st_line_sample(st_geometry(linderos),sample = 0.5))
centros_lineas <- st_cast( centros_lineas,"POINT")
# ============================================================
# 7. TRANSFORMACION A WGS84 PARA LEAFLET
# ============================================================

predio_web <- st_transform(predio, 4326)
lotes_web <- st_transform(lotes, 4326)
vertices_web <- st_transform(vertices, 4326)
linderos_web <- st_transform(linderos, 4326)
centros_web <- st_transform(centros, 4326)

centros_lineas_web <- st_transform(centros_lineas, 4326)
perimetro_web <- st_transform(st_boundary(predio), 4326)
coord_geo <- st_coordinates(vertices_web)
vertices_web$Longitud <- coord_geo[, 1]
vertices_web$Latitud  <- coord_geo[, 2]
fmt <- function(x, decimales = 2) {
  formatC(
    x,
    format = "f",
    digits = decimales,
    big.mark = ","
  )
}

# ============================================================
# 9. POPUP DE POLIGONOS
# ============================================================

lotes_web$Popup <- vapply(
  seq_len(nrow(lotes_web)),
  function(i) {
    nombre <- lotes_web$Nombre[i]
    color  <- lotes_web$Color[i]
    plano  <- lotes_web$Plano[i]
    pdf    <- lotes_web$Mapa_PDF[i]
    tiene_plano <- !is.na(plano) && nzchar(trimws(plano))
    tiene_pdf   <- !is.na(pdf) && nzchar(trimws(pdf))
    imagen_plano <- if (tiene_plano) {
      paste0(
        '<div style=" text-align:center;margin-top:12px;margin-bottom:12px;">',
        '<div style="font-size:13px; font-weight:bold;color:#004080; margin-bottom:8px; ">PLANO PERIMÉTRICO Y DE UBICACIÓN
        </div>','<a href="', htmlEscape(plano, attribute = TRUE), '"
          target="_blank"rel="noopener noreferrer">',
        '<img src="', htmlEscape(plano, attribute = TRUE), '"alt="Plano perimétrico"style="
            width:100%;height:auto;border:1px solid #cccccc;border-radius:6px;background:#f5f5f5;cursor:zoom-in; ">',
        '</a>','<div style="font-size:10px;color:#777777;
          margin-top:4px;">Clic en la imagen para ampliar </div>', '</div>')
      
    } else {
      '<div style="color:#777;text-align:center;">Plano no disponible</div>'
    }
    
    boton_pdf <- if (tiene_pdf) {
      paste0(
        '<a href="', htmlEscape(pdf, attribute = TRUE), '"
          target="_blank"
          rel="noopener noreferrer"
          style="display:block;background:#0056b3;color:white;text-align:center;padding:12px 8px; border-radius:6px;
            text-decoration:none;font-size:13px; font-weight:bold;margin-top:10px;margin-bottom:8px;">',
        '&#128196; Ver PDF - ', nombre,'</a>' )
      
    } else {
      '<div style="color:#777;text-align:center;">PDF no disponible</div>'
    }
    paste0(
      '<div style="font-family:Arial;width:300px;max-width:65vw;">',
      '<div style="background:', color, ';color:white;padding:12px;border-radius:6px;text-align:center;font-size:17px; font-weight:bold; ">',
      toupper(nombre),
      '</div>',
      '<div style="font-size:12px;font-weight:bold;color:#004080;text-align:center; margin-top:12px; margin-bottom:8px;
      "> INFORMACIÓN TÉCNICA PREDIAL </div>',
      '<table style="width:100%;border-collapse:collapse;font-size:12px;">',
      '<tr style="background:#f2f5f8;"><td style="padding:7px;"><b>Área (m²)</b></td><td style="text-align:right;padding:7px;">',
      fmt(lotes_web$Area_m2[i]), ' m²</td></tr>',
      '<tr> <td style="padding:7px;"><b>Área (ha)</b></td><td style="text-align:right;padding:7px;">',
      fmt(lotes_web$Area_ha[i], 4), ' ha</td></tr>',
      '<tr style="background:#f2f5f8;"><td style="padding:7px;"><b>Perímetro</b></td><td style="text-align:right;padding:7px;">', fmt(lotes_web$Perimetro[i]), ' m</td></tr>',
      '<tr> <td style="padding:7px;"><b>Datum</b></td> <td style="text-align:right;padding:7px;">
          WGS 84 </td></tr>',
      '<tr style="background:#f2f5f8;"><td style="padding:7px;"><b>Proyección</b></td><td style="text-align:right;padding:7px;">
          UTM Zona 19 Sur</td></tr>','</table>','<hr style="border:0;border-top:1px solid #ddd;">',
      imagen_plano,boton_pdf,
      '<div style=" text-align:center;color:#777777;font-size:10px;margin-top:12px; ">LEVANTAMIENTO TOPOGRÁFICO Y GEOESPACIAL
        <br>CONSULTORÍA ARBORA <br> Ing. Gorky Florez Castillo </div>','</div>')
  },
  FUN.VALUE = character(1)
)

# ============================================================
# 10. POPUP DE VERTICES
# ============================================================

vertices_web$Popup <- paste0(
  "<div style='font-family:Arial;min-width:220px;'>",
  "<h3 style='color:", vertices_web$Color, ";'>",
  "VÉRTICE ", vertices_web$Vertice, "</h3>",
  "<b>Predio:</b> ", vertices_web$Predio,
  "<hr><b>COORDENADAS UTM</b><br>",
  "<b>Este:</b> ",
  fmt(vertices_web$Este, 3), " m<br>",
  "<b>Norte:</b> ",
  fmt(vertices_web$Norte, 3), " m<br>",
  "<b>Zona:</b> 19 Sur<br>",
  "<b>Datum:</b> WGS 84<br>",
  "<hr><b>COORDENADAS GEOGRÁFICAS</b><br>",
  "<b>Latitud:</b> ",
  round(vertices_web$Latitud, 8), "<br>",
  "<b>Longitud:</b> ",
  round(vertices_web$Longitud, 8),
  "</div>")

linderos_web$Popup <- paste0(
  "<div style='font-family:Arial;min-width:210px;'>",
  "<h3 style='color:", linderos_web$Color, ";'>",
  "INFORMACIÓN DEL LINDERO</h3>",
  "<b>Predio:</b> ", linderos_web$Predio,
  "<hr>",
  "<b>Vértice inicial:</b> ",
  linderos_web$Inicio, "<br>",
  "<b>Vértice final:</b> ",
  linderos_web$Final, "<br>",
  "<b>Distancia:</b> ",
  fmt(linderos_web$Distancia, 4), " m<br>",
  "<b>Azimut:</b> ",
  fmt(linderos_web$Azimut, 2), "°<br>",
  "<b>Azimut inverso:</b> ",
  fmt(linderos_web$Azimut_inverso, 2), "°",
  "</div>")

centros_lineas_web$Etiqueta <- paste0("<div style='text-align:center;'>",
  fmt(centros_lineas_web$Distancia, 4)," m<br>",fmt(centros_lineas_web$Azimut, 1),
  "°</div>")

centros_web$Etiqueta <- paste0(
  "<div style='text-align:center;'>","<b>", centros_web$Nombre, "</b><br>", "Área: ", fmt(centros_web$Area_m2),
  " m²<br>", "Área: ", fmt(centros_web$Area_ha, 4), " ha<br>",
  "Perímetro: ", fmt(centros_web$Perimetro)," m","</div>")

# ============================================================
# 14. PREPARACION DEL ORTOMOSAICO
# ============================================================

orto <- terra::rast(archivo_original)
rgb <- orto[[1:3]]
names(rgb) <- c("Red","Green","Blue")
# ============================================================
# 16. REDUCIR RESOLUCIÓN
# ============================================================
factor_reduccion <- 3
rgb_web <- terra::aggregate(rgb,fact = factor_reduccion,fun = mean,na.rm = TRUE)
rgb_8bit <- rgb_web
for(i in 1:3) {
  valores <- terra::minmax(
    rgb_web[[i]]
  )
  minimo <- valores[1, 1]
  maximo <- valores[2, 1]
  if(maximo > minimo) {
    rgb_8bit[[i]] <-
      (
        (
          rgb_web[[i]] - minimo
        ) /
          (
            maximo - minimo
          )
      ) * 255
  }
}


rgb_8bit <- terra::clamp(rgb_8bit, lower = 0,upper = 255)
rgb_8bit <- terra::round(rgb_8bit)

terra::writeRaster(rgb_8bit,archivo_web,overwrite = TRUE,
                   datatype = "INT1U",gdal = c("COMPRESS=JPEG","JPEG_QUALITY=85","TILED=YES","PHOTOMETRIC=RGB","BIGTIFF=IF_SAFER"))

orto_web <- terra::rast( archivo_web)
if(
  terra::crs(orto_web,describe = TRUE
  )$code != "4326"
) {
  orto_leaflet <- terra::project(
    orto_web,
    "EPSG:4326",
    method = "bilinear"
  )
} else {
  orto_leaflet <- orto_web
}
# ============================================================
# 15. INFORMACION DEL PREDIO GENERAL
# ============================================================

predio_union <- st_union(predio)
area_total <- as.numeric(st_area(predio_union))
perimetro_total <- as.numeric(st_length(st_boundary(predio_union)))
panel_resumen <- paste0(
  
  '<details id="resumen-predial" style="
    background: white;
    padding: 10px 14px;
    border-radius: 8px;
    box-shadow: 0 2px 8px rgba(0,0,0,0.35);
    font-family: Arial;
    min-width: 200px;
    max-width: 260px;
  ">',
  
  # ENCABEZADO INTERACTIVO
  
  '<summary style="
    cursor: pointer;
    font-size: 13px;
    font-weight: bold;
    color: #174A38;
    user-select: none;
    padding: 5px 0;
  ">
    RESUMEN DEL PREDIO
  </summary>',
  
  # CONTENIDO DEL PANEL
  
  '<div style="
    font-size: 12px;
    color: #444444;
    line-height: 1.5;
    padding-top: 5px;
  ">',
  
  '<hr style="border:0;border-top:1px solid #cccccc;">',
  
  '<b>Área total:</b><br>',
  fmt(area_total), ' m²<br><br>',
  
  '<b>Área total (ha):</b><br>',
  fmt(area_total / 10000, 4), ' ha<br><br>',
  
  '<b>Perímetro general:</b><br>',
  fmt(perimetro_total), ' m<br><br>',
  
  '<b>Número de polígonos:</b> ',
  nrow(lotes), '<br>',
  
  '<b>Sistema:</b> WGS84 UTM 19S',
  
  '</div>',
  
  '</details>'
)

library(leaflet.extras2)
visor <- leaflet(
  options = leafletOptions(minZoom = 3, maxZoom = 24,preferCanvas = FALSE)) %>%
  addProviderTiles(providers$Esri.WorldImagery,group = "Imagen satelital",
    options = providerTileOptions(maxZoom = 24,maxNativeZoom = 19)) %>%
  addProviderTiles(
    providers$OpenStreetMap,
    group = "Mapa de calles",
    options = providerTileOptions(
      maxZoom = 24,
      maxNativeZoom = 19)) %>%
  # ORTOMOSAICO
  leafem::addRasterRGB( x =orto_leaflet,r = 1,g = 2,b =3,opacity =1,group =
                          "Ortomosaico",project =FALSE,maxBytes = 100 * 1024 * 1024)%>%
  # POLIGONOS
  addPolygons(
    
    data = lotes_web,
    
    color = ~Color,
    weight = 2,
    
    fillColor = ~Color,
    fillOpacity = 0.30,
    opacity = 1,
    
    popup = ~Popup,
    
    popupOptions = popupOptions(
      maxWidth = 380,
      minWidth = 220,
      maxHeight = 480,
      autoPan = TRUE,
      closeButton = TRUE,
      keepInView = TRUE
    ),
    
    label = ~Nombre,
    
    group = "Polígonos",
    
    highlightOptions = highlightOptions(
      weight = 4,
      fillOpacity = 0.55,
      bringToFront = FALSE
    )
    
  ) %>%
  # PERIMETRO GENERAL
  addPolylines(
    data = perimetro_web, color = "#FFFF00",weight = 4,opacity = 1,
    dashArray = "8,5",group = "Perímetro general",popup = paste0(
      "<b>PERÍMETRO GENERAL</b><hr>","<b>Área:</b> ",fmt(area_total), " m²<br>","<b>Área:</b> ",
      fmt(area_total / 10000, 4), " ha<br>","<b>Perímetro:</b> ",fmt(perimetro_total), " m")) %>%
  addPolylines(
    data = linderos_web, color = ~Color, weight = 3, opacity = 1, popup = ~Popup, group = "Linderos", label = ~paste0(
      Inicio, " - ", Final, ": ", round(Distancia, 3), " m")) %>%
  addCircleMarkers(data = vertices_web, radius = 5, color = ~Color, weight = 2, fillColor = "#000000",
    fillOpacity = 1, popup = ~Popup, label = ~Vertice, group = "Vértices") %>%
  addLabelOnlyMarkers(
    data = vertices_web,label = ~Vertice,group = "Nombre de vértices",labelOptions = labelOptions(
      noHide = TRUE, direction = "right",offset = c(6, -6), textOnly = TRUE, style = list(
        "color" = "#000000", "font-family" = "Arial","font-weight" = "bold",
        "font-size" = "12px","text-shadow" = paste(  "-1px -1px 0 white,", "1px -1px 0 white,",
                                                     "-1px 1px 0 white,", "1px 1px 0 white"))) ) %>%
  addLabelOnlyMarkers(
    data = centros_lineas_web,label = lapply(centros_lineas_web$Etiqueta, HTML),
    group = "Distancias y azimuts",
    labelOptions = labelOptions( noHide = TRUE,direction = "center",textOnly = TRUE,
      style = list( "color" = "#000000","background-color" = "white",
        "font-family" = "Arial","font-size" = "10px","font-weight" = "bold","padding" = "2px 4px",
        "border-radius" = "3px","box-shadow" = "0 1px 3px #555"))) %>%
  addLabelOnlyMarkers(
    data = centros_web,label = lapply( centros_web$Etiqueta,HTML),
    group = "Información de polígonos",
    labelOptions = labelOptions( noHide = TRUE,direction = "center",textOnly = TRUE,style = list("color" = "#000000",
        "background-color" = "rgba(255,255,255,0.90)", "font-family" = "Arial", "font-size" = "12px",
        "font-weight" = "bold", "padding" = "7px","border" = "1px solid black", "border-radius" = "5px" )) ) %>%
  addLegend(
    position = "bottomright",
    colors = c("#FF0000", "#0066FF", "#CC00FF", "#FFFF00"),
    labels = c("Polígono 1","Polígono 2","Polígono 3","Perímetro general"),
    opacity = 0.8, title = "LEYENDA" ) %>%
  addLayersControl(
    baseGroups = c("Imagen satelital", "Mapa de calles"),
    overlayGroups = c("Ortomosaico","Polígonos","Perímetro general","Linderos", "Vértices","Nombre de vértices",
                      "Distancias y azimuts","Información de polígonos"),
    position = "topright", options = layersControlOptions(collapsed = TRUE)) %>%
  addControl(
    html = htmltools::HTML(panel_resumen),
    position = "bottomleft",
    className = "panel-resumen-predial"
  )%>%
  addScaleBar(position = "bottomleft", options = scaleBarOptions(metric = TRUE,imperial = FALSE) ) %>%
  addFullscreenControl(position = "topleft") %>%
  addControlGPS() %>%
  addMeasure(
    position = "topleft",
    primaryLengthUnit = "meters",
    secondaryLengthUnit = "kilometers",
    primaryAreaUnit = "sqmeters",
    secondaryAreaUnit = "hectares",
    activeColor = "#FF6600",
    completedColor = "#00AA00") %>%
  hideGroup("Mapa de calles") %>%
  hideGroup("Información de polígonos")%>%
  
  leaflet.extras::addDrawToolbar(
    targetGroup ="Dibujos",
    polylineOptions =leaflet.extras::drawPolylineOptions
    (shapeOptions = leaflet.extras::drawShapeOptions(color = "#FF6600", weight =3)),
    polygonOptions =
      leaflet.extras::drawPolygonOptions( showArea =TRUE,shapeOptions =
                                            leaflet.extras::drawShapeOptions( color ="#FF6600", weight =3, fillOpacity = 0.25)),
    rectangleOptions =
      leaflet.extras::drawRectangleOptions( shapeOptions =leaflet.extras::drawShapeOptions(color =
                                                                                             "#FF6600",weight =3,fillOpacity =0.20)),circleOptions =
      leaflet.extras::drawCircleOptions(shapeOptions =
                                          leaflet.extras::drawShapeOptions(color ="#FF6600", weight =3, fillOpacity =0.20 )),
    markerOptions =leaflet.extras::drawMarkerOptions(),
    circleMarkerOptions =leaflet.extras::drawCircleMarkerOptions(),
    editOptions = leaflet.extras::editToolbarOptions(edit =TRUE, remove = TRUE))%>%
  
  leaflet.extras::addSearchOSM(options =leaflet.extras::searchOptions(autoCollapse = TRUE, minLength =2,zoom =17 ))

bbox <- st_bbox(predio_web)

visor <- visor %>%
  fitBounds(lng1 = as.numeric(bbox["xmin"]),lat1 = as.numeric(bbox["ymin"]),
    lng2 = as.numeric(bbox["xmax"]),lat2 = as.numeric(bbox["ymax"]))


visor


library(base64enc)

archivo_logo <- "C:/Users/USER/Downloads/R para Facebbok/33_Visor Inmobiliario casa/PNG/Logo2.png"

logo_base64 <- base64enc::dataURI(
  file = archivo_logo,
  mime = "image/png"
)

mapa <- visor %>%
  addControl(
    html = htmltools::HTML(
      paste0(
        '<img src="', logo_base64, '"
        style="
          width:150px;
          max-width:35vw;
          height:auto;
          background:transparent;
          border:none;
          pointer-events:none;
        ">'
      )
    ),
    position = "bottomleft",
    className = "logo-empresa"
  )

# EXPORTAR VISOR
archivo_html <- "Visor.html"

htmlwidgets::saveWidget(
  mapa,
  archivo_html,
  selfcontained = FALSE,
  title = "Visor"
)

