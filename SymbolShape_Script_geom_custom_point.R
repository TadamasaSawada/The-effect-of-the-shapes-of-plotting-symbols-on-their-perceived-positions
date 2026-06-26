# Project: The effect of the shapes of plotting symbols on their perceived positions
# Author: "TadamasaSawada"
# Date: "2026-06-03"
# This script adds new plotting symbols (ids=26-30) for ggplot2.

# The symbols shapes were designed using Adobe Illustrator CS6
# This code were developed with the assistance of OpenAI's ChatGPT.
# The generated code was reviewed, modified, and validated by the author.

# The new and existing symbols can be used from:
#  "geom_custom_point"
# Refer "SymbolShape_Script_sample.R" to see how to use them.


library(grid)
library(ggplot2)


# Functions for reading SVG code -----------------------------------------------

extract_numbers <- function(s) {
  as.numeric(unlist(regmatches(
    s,
    gregexpr("-?\\d*\\.?\\d+(?:[eE][-+]?\\d+)?", s)
  )))
}

parse_svg_path <- function(d, n_bezier = 20) {
  
  # clean string
  d <- gsub("[\n\r\t]", " ", d)
  d <- gsub("\\s+", " ", d)
  
  tokens <- regmatches(d, gregexpr("[A-Za-z][^A-Za-z]*", d))[[1]]
  
  current <- c(0,0)
  start <- c(0,0)
  pts <- list()
  
  last_cmd <- NULL
  last_cubic_P2 <- NULL
  
  bezier_point <- function(t, P0, P1, P2, P3) {
    (1-t)^3 * P0 +
      3*(1-t)^2*t * P1 +
      3*(1-t)*t^2 * P2 +
      t^3 * P3
  }
  
  sample_bezier <- function(P0, P1, P2, P3) {
    t <- seq(0,1,length.out=n_bezier)
    cbind(
      bezier_point(t, P0[1], P1[1], P2[1], P3[1]),
      bezier_point(t, P0[2], P1[2], P2[2], P3[2])
    )
  }
  
  for (tk in tokens) {
    
    cmd <- substr(tk,1,1)
    nums <- extract_numbers(substr(tk, 2, nchar(tk)))
    
    if (cmd == "M") {
      current <- nums[1:2]
      start <- current
      pts[[length(pts)+1]] <- matrix(current, ncol=2)
      
      # additional pairs are treated as L
      if (length(nums) > 2) {
        for (i in seq(3, length(nums), by=2)) {
          current <- nums[i:(i+1)]
          pts[[length(pts)+1]] <- matrix(current, ncol=2)
        }
      }
      
      last_cubic_P2 <- NULL
      last_cmd <- cmd
    }
    if (cmd == "m") {
      current <- current + nums[1:2]
      start <- current
      pts[[length(pts)+1]] <- matrix(current, ncol=2)
      
      if (length(nums) > 2) {
        for (i in seq(3, length(nums), by=2)) {
          current <- current + nums[i:(i+1)]
          pts[[length(pts)+1]] <- matrix(current, ncol=2)
        }
      }
      
      last_cubic_P2 <- NULL
      last_cmd <- cmd
    }
    
    if (cmd == "L") {
      for (i in seq(1, length(nums), by=2)) {
        current <- nums[i:(i+1)]
        pts[[length(pts)+1]] <- matrix(current, ncol=2)
      }
      
      last_cubic_P2 <- NULL
      last_cmd <- cmd
    }
    if (cmd == "l") {
      for (i in seq(1, length(nums), by=2)) {
        current <- current + nums[i:(i+1)]
        pts[[length(pts)+1]] <- matrix(current, ncol=2)
      }
      
      last_cubic_P2 <- NULL
      last_cmd <- cmd
    }
    
    if (cmd == "H") {
      for (x in nums) {
        current[1] <- x
        pts[[length(pts)+1]] <- matrix(current, ncol=2)
      }
      
      last_cubic_P2 <- NULL
      last_cmd <- cmd
    }
    if (cmd == "h") {
      for (dx in nums) {
        current[1] <- current[1] + dx
        pts[[length(pts)+1]] <- matrix(current, ncol=2)
      }
      
      last_cubic_P2 <- NULL
      last_cmd <- cmd
    }
    
    if (cmd == "V") {
      for (y in nums) {
        current[2] <- y
        pts[[length(pts)+1]] <- matrix(current, ncol=2)
      }
      
      last_cubic_P2 <- NULL
      last_cmd <- cmd
    }
    if (cmd == "v") {
      for (dy in nums) {
        current[2] <- current[2] + dy
        pts[[length(pts)+1]] <- matrix(current, ncol=2)
      }
      
      last_cubic_P2 <- NULL
      last_cmd <- cmd
    }
    
    if (cmd == "C") {
      for (i in seq(1, length(nums), by=6)) {
        P0 <- current
        P1 <- nums[i:(i+1)]
        P2 <- nums[(i+2):(i+3)]
        P3 <- nums[(i+4):(i+5)]
        
        pts[[length(pts)+1]] <- sample_bezier(P0, P1, P2, P3)
        current <- P3
        last_cubic_P2 <- P2
        last_cmd <- "C"
      }
    }
    if (cmd == "c") {
      for (i in seq(1, length(nums), by=6)) {
        P0 <- current
        P1 <- current + nums[i:(i+1)]
        P2 <- current + nums[(i+2):(i+3)]
        P3 <- current + nums[(i+4):(i+5)]
        
        pts[[length(pts)+1]] <- sample_bezier(P0, P1, P2, P3)
        current <- P3
        last_cubic_P2 <- P2
        last_cmd <- "c"
      }
    }
    
    if (cmd == "S") {
      for (i in seq(1, length(nums), by=4)) {
        P0 <- current
        if (!is.null(last_cubic_P2) && last_cmd %in% c("C","c","S","s"))
        {
          P1 <- 2 * P0 - last_cubic_P2
        } else {
          P1 <- P0
        }
        
        P2 <- nums[i:(i+1)]
        P3 <- nums[(i+2):(i+3)]
        
        pts[[length(pts)+1]] <- sample_bezier(P0, P1, P2, P3)
        current <- P3
        last_cubic_P2 <- P2
        last_cmd <- "S"
      }
    }
    if (cmd == "s") {
      for (i in seq(1, length(nums), by=4)) {
        P0 <- current
        if (!is.null(last_cubic_P2) && last_cmd %in% c("C","c","S","s"))
        { 
          P1 <- 2 * P0 - last_cubic_P2
        } else {
          P1 <- P0
        }
        
        P2 <- current + nums[i:(i+1)]
        P3 <- current + nums[(i+2):(i+3)]
        
        pts[[length(pts)+1]] <- sample_bezier(P0, P1, P2, P3)
        current <- P3
        last_cubic_P2 <- P2
        last_cmd <- "s"
      }
    }
    
    if (cmd == "Z" || cmd == "z") {
      current <- start
      pts[[length(pts)+1]] <- matrix(current, ncol=2)
      
      last_cubic_P2 <- NULL
      last_cmd <- cmd
    }
  }
  
  do.call(rbind, pts)
}


# New symbol shapes ------------------------------------------------------------

#  Designed using Adobe Illustrator CS6
#  Area size = 1 cm^2
d_fatplus <- "M6.204-12.411v-6.207h-6.207h-6.203v6.207c0,3.427-2.777,6.203-6.208,6.203h-6.203v6.204v6.211h6.203
	c3.431,0,6.208,2.776,6.208,6.203v6.208h6.203h6.207V12.41c0-3.427,2.776-6.203,6.211-6.203h6.2v-6.211v-6.204h-6.2
	C8.98-6.208,6.204-8.984,6.204-12.411z"

d_fatcross <- "M-4.4-13.165l-4.385-4.392l-4.392,4.392l-4.384,4.388l4.384,4.393c2.428,2.42,2.428,6.348,0,8.776l-4.384,4.384l4.384,4.392
	l4.392,4.393l4.385-4.393c2.428-2.428,6.356-2.428,8.784,0l4.392,4.393l4.389-4.393l4.392-4.384l-4.392-4.392
	c-2.425-2.429-2.425-6.356,0-8.776l4.392-4.393l-4.392-4.388l-4.389-4.392l-4.392,4.392C1.956-10.74-1.972-10.74-4.4-13.165z"

d_octagram <- "M-21.016,0c0,0,7.268-2.614,8.356-5.241c1.088-2.628-2.196-9.612-2.196-9.612s6.987,3.288,9.614,2.2
	C-2.614-13.743,0-21.016,0-21.016s2.614,7.272,5.241,8.361c2.627,1.088,9.614-2.2,9.614-2.2S11.572-7.87,12.66-5.242
	C13.748-2.615,21.016,0,21.016,0s-7.268,2.616-8.355,5.242c-1.088,2.627,2.195,9.613,2.195,9.613s-6.986-3.288-9.614-2.2
	C2.614,13.743,0,21.016,0,21.016s-2.614-7.273-5.242-8.361c-2.626-1.088-9.614,2.2-9.614,2.2s3.284-6.986,2.196-9.613
	C-13.748,2.615-21.016,0-21.016,0z"

d_abacusH <- "20.977,4.989 0,14.174 -20.976,4.989 -20.976,-4.989 0,-14.173 20.977,-4.989"

pts_fatplus  <- parse_svg_path(d_fatplus)
pts_fatcross <- parse_svg_path(d_fatcross)
pts_octagram <- parse_svg_path(d_octagram, n_bezier = 50)

pts_abacusH <- t(matrix(extract_numbers(d_abacusH), ncol=6))
pts_abacusH <- rbind(pts_abacusH, pts_abacusH[1,])

pts_abacusV <- cbind(pts_abacusH[,2],pts_abacusH[,1])
pts_abacusV <- pts_abacusV[nrow(pts_abacusV):1, ]

pts_fatplus  <- pts_fatplus/42.66
pts_fatcross <- pts_fatcross/42.66
pts_octagram <- pts_octagram/42.66
pts_abacusH  <- pts_abacusH/42.66
pts_abacusV  <- pts_abacusV/42.66


# Assigning IDs to new symbols -------------------------------------------------

SymbolShape_registry <- new.env()
SymbolShape_registry[["FatPlus"]]  <- pts_fatplus
SymbolShape_registry[["FatCross"]] <- pts_fatcross
SymbolShape_registry[["Star8"]]    <- pts_octagram
SymbolShape_registry[["abacusH"]]  <- pts_abacusH
SymbolShape_registry[["abacusV"]]  <- pts_abacusV

SymbolShape_registry <- list(
  "26" = pts_fatplus,
  "27" = pts_fatcross,
  "28" = pts_octagram,
  "29" = pts_abacusH,
  "30" = pts_abacusV
)


# Integrating new symbols into ggplot2 -----------------------------------------

scale_shape_custom <- function(...) {
  scale_shape_identity(..., guide = "legend")
}

GeomCustomPoint <- ggproto(
  "GeomCustomPoint", Geom,
  
  required_aes = c("x", "y"),
  
  default_aes = aes(
    shape = 21,
    colour = "black",
    fill = "black",
    size = 1.5,
    stroke = 0.5,
    alpha = NA
  ),
  
  draw_panel = function(data, panel_params, coord) {
    
    coords <- coord$transform(data, panel_params)
    size_mm <- coords$size * 2.5
    
    grobs <- lapply(seq_len(nrow(coords)), function(i) {
      
      shape <- as.numeric(coords$shape[i])
      
      gp <- gpar(
        col = scales::alpha(coords$colour[i], coords$alpha[i]),
        fill = scales::alpha(coords$fill[i], coords$alpha[i]),
        lwd = coords$stroke[i]
      )
      
      if (shape < 26) {
        pointsGrob(
          x = unit(coords$x[i], "native"),
          y = unit(coords$y[i], "native"),
          pch = shape,
          size = unit(size_mm[i], "mm"),
          gp = gp
        )
      } else {
        key <- as.character(shape)
        if (!key %in% names(SymbolShape_registry)) return(nullGrob())
        
        sym <- SymbolShape_registry[[key]]
        
        polygonGrob(
          x = unit(coords$x[i], "native") + sym[,1] * unit(size_mm[i], "mm"),
          y = unit(coords$y[i], "native") + sym[,2] * unit(size_mm[i], "mm"),
          gp = gp
        )
      }
    })
    
    do.call(grobTree, grobs)
  },
  
  # Legend drawing
  draw_key = function(data, params, size) {
    
    shape <- as.numeric(data$shape)
    
    gp <- gpar(
      col = data$colour,
      fill = data$fill,
      lwd = data$stroke
    )
    
    # Normalize size inside legend
    key_size_mm <- size * 0.6   # tuning factor (important)
    
    if (shape < 26) {
      
      pointsGrob(
        0.5, 0.5,
        pch = shape,
        size = unit(key_size_mm, "mm"),
        gp = gp
      )
      
    } else {
      
      key <- as.character(shape)
      if (!key %in% names(SymbolShape_registry)) return(nullGrob())
      
      sym <- SymbolShape_registry[[key]]
      
      polygonGrob(
        x = 0.5 + sym[,1] * 0.6,   # normalized to key box
        y = 0.5 + sym[,2] * 0.6,
        gp = gp
      )
    }
  }
)


geom_custom_point <- function(mapping = NULL, data = NULL, ..., na.rm = FALSE, add_shape_scale = TRUE) {
  layer_obj <- layer(
    geom = GeomCustomPoint,
    mapping = mapping,
    data = data,
    stat = "identity",
    position = "identity",
    params = list(na.rm = na.rm, ...)
  )
  
  if (add_shape_scale) {
    return(list(layer_obj, scale_shape_identity(guide = "none")))
  } else {
    return(layer_obj)
  }
}


# Cleaning memory ---------------------------------------------------------

rm(extract_numbers, parse_svg_path)
rm(d_abacusH,d_fatcross,d_fatplus,d_octagram)
rm(pts_abacusH,pts_abacusV,pts_fatcross,pts_fatplus,pts_octagram)
