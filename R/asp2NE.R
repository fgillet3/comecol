#' Conversion of aspect into northern and eastern components
#'
#' Converts an 'aspect' variable (in degrees or as lettters) into northern and eastern components.
#' Aspect must be expressed in degrees (between 0 and 360) 
#' or as strings of 1, 2 or 3 letters (e.g. N, NNE, SW or SO).
#' 
#' @author François Gillet, 2018-12-27
#' @param aspect a numeric vector of aspect in degrees or as letters.
#' @return A data frame with independent components of aspect:
#' Northness (cosine of aspect) and Eastness (sine of aspect), ranging from -1 to 1.
#' @export
#' @examples
#' # From a vector of numeric values (aspect in degrees)
#' deg <- c(0, 45, 90, 180, 360)
#' asp2NE(deg)
#' 
#' # From a vector of characters (aspect expressed as letters)
#' # Note that West may be expressed by W or O
#' expo.c <- c("N", "S", "", "?", "NNE", "WSW", "OSO")
#' asp2NE(expo.c)
#' 
#' # The same but as factor
#' expo.f <- factor(c("N", "S", "NNE", "WSW", "S", "W"))
#' asp2NE(expo.f)

asp2NE <- function(aspect) {
  if (is.numeric(aspect)) {
    aa <- data.frame(Aspect = aspect,
                     Northness = NA,
                     Eastness = NA)
    aa$Northness <- round(cos(aspect * pi / 180), 4)
    aa$Eastness <- round(sin(aspect * pi / 180), 4)
  } else {
    if (is.factor(aspect) | is.character(aspect)) {
      aa <- data.frame(
        Aspect = as.character(aspect),
        Degrees = 999,
        Northness = NA,
        Eastness = NA)
      aa$Degrees[aa$Aspect == "S"] <- 180
      aa$Degrees[aa$Aspect == "N"] <- 0
      aa$Degrees[aa$Aspect == "E"] <- 90
      aa$Degrees[aa$Aspect == "W"] <- 270
      aa$Degrees[aa$Aspect == "O"] <- 270
      aa$Degrees[aa$Aspect == "SE"] <- 135
      aa$Degrees[aa$Aspect == "SW"] <- 225
      aa$Degrees[aa$Aspect == "SO"] <- 225
      aa$Degrees[aa$Aspect == "NE"] <- 45
      aa$Degrees[aa$Aspect == "NW"] <- 315
      aa$Degrees[aa$Aspect == "NO"] <- 315
      aa$Degrees[aa$Aspect == "SSE"] <- 157.5
      aa$Degrees[aa$Aspect == "SSW"] <- 202.5
      aa$Degrees[aa$Aspect == "WSW"] <- 247.5
      aa$Degrees[aa$Aspect == "WNW"] <- 292.5
      aa$Degrees[aa$Aspect == "NNW"] <- 337.5
      aa$Degrees[aa$Aspect == "SSO"] <- 202.5
      aa$Degrees[aa$Aspect == "OSO"] <- 247.5
      aa$Degrees[aa$Aspect == "ONO"] <- 292.5
      aa$Degrees[aa$Aspect == "NNO"] <- 337.5
      aa$Degrees[aa$Aspect == "NNE"] <- 22.5
      aa$Degrees[aa$Aspect == "ENE"] <- 67.5
      aa$Degrees[aa$Aspect == "ESE"] <- 112.5
      aa$Northness[aa$Degrees < 999] <- round(cos(aa$Degrees[aa$Degrees < 999] *
                                                    pi / 180), 4)
      aa$Eastness[aa$Degrees < 999] <- round(sin(aa$Degrees[aa$Degrees < 999] *
                                                   pi / 180), 4)
      aa$Northness[aa$Degrees == 999] <- NA
    } else
      cat("Aspect must be expressed in degrees (between 0 and 360)", "\n",
          " or as strings of 1, 2 or 3 letters (e.g. N, NNE, SW or SO)", "\n")
  }
  aa
}
