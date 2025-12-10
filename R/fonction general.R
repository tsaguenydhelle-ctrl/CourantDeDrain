#' MOSFET Drain Current in Cutoff Region
#'
#' Returns the drain current when the MOSFET is in cutoff region.
#' In this region, the gate-source voltage is below threshold (VGS < Vth),
#' therefore the drain current is zero.
#'
#' @return Numeric value equal to 0 (A).
#' @examples
#' id_coupure()
id_coupure <- function() {
  return(0)
}

#' MOSFET Drain Current in Linear (Triode) Region
#'
#' Computes the drain current ID for an NMOS transistor operating
#' in the linear (triode) region: VDS < VGS - Vth.
#'
#' Formula:
#' \deqn{ID = k_n[(V_{GS} - V_{th})V_{DS} - \frac{V_{DS}^2}{2}]}
#'
#' @param VGS Gate-source voltage (V).
#' @param VDS Drain-source voltage (V).
#' @param Vth Threshold voltage (V).
#' @param kn Transconductance coefficient (A/V²).
#'
#' @return Drain current ID (A).
#' @examples
#' id_lineaire(VGS = 3, VDS = 1, Vth = 1, kn = 0.5)
id_lineaire <- function(VGS, VDS, Vth, kn) {
  ID <- kn * ((VGS - Vth) * VDS - (VDS^2) / 2)
  return(ID)
}

#' MOSFET Drain Current in Saturation Region
#'
#' Computes the drain current ID for an NMOS transistor operating
#' in saturation region: VDS ≥ VGS - Vth.
#'
#' Formula:
#' \deqn{ID = \frac{1}{2} k_n (V_{GS} - V_{th})^2}
#'
#' @param VGS Gate-source voltage (V).
#' @param Vth Threshold voltage (V).
#' @param kn Transconductance coefficient (A/V²).
#'
#' @return Drain current ID (A).
#' @examples
#' id_saturation(VGS = 3, Vth = 1, kn = 0.5)
id_saturation <- function(VGS, Vth, kn) {
  ID <- 0.5 * kn * (VGS - Vth)^2
  return(ID)
}

#' Determine MOSFET Operating Region
#'
#' Determines the operating region of an NMOS:
#' \itemize{
#'   \item \strong{"Coupure"}: cutoff region (VGS < Vth)
#'   \item \strong{"Linéaire"}: linear/triode region (VDS < VGS - Vth)
#'   \item \strong{"Saturation"}: saturation region (VDS ≥ VGS - Vth)
#' }
#'
#' @param VGS Gate-source voltage (V).
#' @param VDS Drain-source voltage (V).
#' @param Vth Threshold voltage (V).
#'
#' @return A string indicating the region: "Coupure", "Linéaire", or "Saturation".
#' @examples
#' region_mosfet(VGS = 3, VDS = 1, Vth = 1)
region_mosfet <- function(VGS, VDS, Vth) {
  if (VGS < Vth) {
    return("Coupure")
  } else if (VDS < (VGS - Vth)) {
    return("Linéaire")
  } else {
    return("Saturation")
  }
}

#' NMOS Drain Current Model (All Regions)
#'
#' Computes the MOSFET drain current ID based on the operating region.
#'
#' The function automatically determines the region (cutoff, linear,
#' or saturation) and calls the appropriate current model.
#'
#' @param VGS Gate-source voltage (V).
#' @param VDS Drain-source voltage (V).
#' @param Vth Threshold voltage (V).
#' @param kn Transconductance coefficient (A/V²).
#'
#' @return Drain current ID (A).
#' @examples
#' id_mosfet(VGS = 3, VDS = 2, Vth = 1, kn = 0.5)
id_mosfet <- function(VGS, VDS, Vth, kn) {
  reg <- region_mosfet(VGS, VDS, Vth)

  if (reg == "Coupure") {
    return(id_coupure())
  } else if (reg == "Linéaire") {
    return(id_lineaire(VGS, VDS, Vth, kn))
  } else {
    return(id_saturation(VGS, Vth, kn))
  }
}

#' MOSFET Saturation Voltage VDS(sat)
#'
#' Computes the drain-source voltage required to enter saturation:
#' \deqn{V_{DS,sat} = V_{GS} - V_{th}}
#'
#' @param VGS Gate-source voltage (V).
#' @param Vth Threshold voltage (V).
#'
#' @return Saturation voltage VDS(sat) (V).
#' @examples
#' vds_sat(VGS = 3, Vth = 1)
vds_sat <- function(VGS, Vth) {
  return(VGS - Vth)
}

#' Generate ID–VDS Curve for a Given Gate Voltage
#'
#' Produces a data frame of the drain current ID as a function
#' of VDS for a fixed value of VGS.
#'
#' Useful for plotting MOSFET characteristic curves.
#'
#' @param VGS Gate-source voltage (V).
#' @param Vth Threshold voltage (V).
#' @param kn Transconductance coefficient (A/V²).
#' @param VDS_max Maximum drain-source voltage for the curve (V).
#'
#' @return A data frame with two columns:
#' \describe#' MOSFET Drain Current in Cutoff Region
#'
#' Returns the drain current when the MOSFET is in cutoff region.
#' In this region, the gate-source voltage is below threshold (VGS < Vth),
#' therefore the drain current is zero.
#'
#' @return Numeric value equal to 0 (A).
#' @examples
#' id_coupure()
id_coupure <- function() {
  return(0)
}

#' MOSFET Drain Current in Linear (Triode) Region
#'
#' Computes the drain current ID for an NMOS transistor operating
#' in the linear (triode) region: VDS < VGS - Vth.
#'
#' Formula:
#' \deqn{ID = k_n[(V_{GS} - V_{th})V_{DS} - \frac{V_{DS}^2}{2}]}
#'
#' @param VGS Gate-source voltage (V).
#' @param VDS Drain-source voltage (V).
#' @param Vth Threshold voltage (V).
#' @param kn Transconductance coefficient (A/V²).
#'
#' @return Drain current ID (A).
#' @examples
#' id_lineaire(VGS = 3, VDS = 1, Vth = 1, kn = 0.5)
id_lineaire <- function(VGS, VDS, Vth, kn) {
  ID <- kn * ((VGS - Vth) * VDS - (VDS^2) / 2)
  return(ID)
}

#' MOSFET Drain Current in Saturation Region
#'
#' Computes the drain current ID for an NMOS transistor operating
#' in saturation region: VDS ≥ VGS - Vth.
#'
#' Formula:
#' \deqn{ID = \frac{1}{2} k_n (V_{GS} - V_{th})^2}
#'
#' @param VGS Gate-source voltage (V).
#' @param Vth Threshold voltage (V).
#' @param kn Transconductance coefficient (A/V²).
#'
#' @return Drain current ID (A).
#' @examples
#' id_saturation(VGS = 3, Vth = 1, kn = 0.5)
id_saturation <- function(VGS, Vth, kn) {
  ID <- 0.5 * kn * (VGS - Vth)^2
  return(ID)
}

#' Determine MOSFET Operating Region
#'
#' Determines the operating region of an NMOS:
#' \itemize{
#'   \item \strong{"Coupure"}: cutoff region (VGS < Vth)
#'   \item \strong{"Linéaire"}: linear/triode region (VDS < VGS - Vth)
#'   \item \strong{"Saturation"}: saturation region (VDS ≥ VGS - Vth)
#' }
#'
#' @param VGS Gate-source voltage (V).
#' @param VDS Drain-source voltage (V).
#' @param Vth Threshold voltage (V).
#'
#' @return A string indicating the region: "Coupure", "Linéaire", or "Saturation".
#' @examples
#' region_mosfet(VGS = 3, VDS = 1, Vth = 1)
region_mosfet <- function(VGS, VDS, Vth) {
  if (VGS < Vth) {
    return("Coupure")
  } else if (VDS < (VGS - Vth)) {
    return("Linéaire")
  } else {
    return("Saturation")
  }
}

#' NMOS Drain Current Model (All Regions)
#'
#' Computes the MOSFET drain current ID based on the operating region.
#'
#' The function automatically determines the region (cutoff, linear,
#' or saturation) and calls the appropriate current model.
#'
#' @param VGS Gate-source voltage (V).
#' @param VDS Drain-source voltage (V).
#' @param Vth Threshold voltage (V).
#' @param kn Transconductance coefficient (A/V²).
#'
#' @return Drain current ID (A).
#' @examples
#' id_mosfet(VGS = 3, VDS = 2, Vth = 1, kn = 0.5)
id_mosfet <- function(VGS, VDS, Vth, kn) {
  reg <- region_mosfet(VGS, VDS, Vth)

  if (reg == "Coupure") {
    return(id_coupure())
  } else if (reg == "Linéaire") {
    return(id_lineaire(VGS, VDS, Vth, kn))
  } else {
    return(id_saturation(VGS, Vth, kn))
  }
}

#' MOSFET Saturation Voltage VDS(sat)
#'
#' Computes the drain-source voltage required to enter saturation:
#' \deqn{V_{DS,sat} = V_{GS} - V_{th}}
#'
#' @param VGS Gate-source voltage (V).
#' @param Vth Threshold voltage (V).
#'
#' @return Saturation voltage VDS(sat) (V).
#' @examples
#' vds_sat(VGS = 3, Vth = 1)
vds_sat <- function(VGS, Vth) {
  return(VGS - Vth)
}

#' Generate ID–VDS Curve for a Given Gate Voltage
#'
#' Produces a data frame of the drain current ID as a function
#' of VDS for a fixed value of VGS.
#'
#' Useful for plotting MOSFET characteristic curves.
#'
#' @param VGS Gate-source voltage (V).
#' @param Vth Threshold voltage (V).
#' @param kn Transconductance coefficient (A/V²).
#' @param VDS_max Maximum drain-source voltage for the curve (V).
#'
#' @return A data frame with two columns:
#' \describe{
#'   \item{VDS}{Drain-source voltage values}
#'   \item{ID}{Corresponding drain current values}
#' }
#'
#' @examples
#' ID <- courbe_id_vds(VGS = 3, Vth = 1, kn = 0.5)
#' plot(df$VDS, df$ID, type="l")
courbe_id_vds <- function(VGS, Vth, kn, VDS_max = 5) {
  VDS <- seq(0, VDS_max, length.out = 100)
  ID <- sapply(VDS, function(v) id_mosfet(VGS, v, Vth, kn))
  return(data.frame(VDS, ID))
}

#'
#' @examples
#' ID <- courbe_id_vds(VGS = 3, Vth = 1, kn = 0.5)
#' plot(df$VDS, df$ID, type="l")
courbe_id_vds <- function(VGS, Vth, kn, VDS_max = 5) {
  VDS <- seq(0, VDS_max, length.out = 100)
  ID <- sapply(VDS, function(v) id_mosfet(VGS, v, Vth, kn))
  return(data.frame(VDS, ID))
}

