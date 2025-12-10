#----------------------------------
# AUTOMATIC BRIGHTNESS SYSTEM
#-----------------------------------

#' Read Light Sensor Value (Lux)
#'
#' Simulates a light sensor measurement by returning a value
#' between 0 and 1000 lux.
#'
#' @return Numeric value representing ambient light intensity.
#' @export
LightSensorReading <- function() {
  lumiere <- runif(1, min = 0, max = 1000)
  return(lumiere)
}

#' Compute Optimal Screen Brightness (0-100%)
#'
#' Calculates the optimal brightness level based on ambient
#' light. Darker environment means lower brightness.
#'
#' @param lux Light intensity in lux.
#'
#' @return Numeric brightness percentage between 5 and 100.
#' @export
ComputeBrightnessLevel <- function(lux) {
  brightness <- (lux / 1000) * 100
  brightness <- max(5, min(brightness, 100))
  return(brightness)
}

#' Adjust Drain Current Based on Brightness
#'
#' Models drain current variation proportional to screen brightness.
#' Max current = 20 mA.
#'
#' @param brightness Screen brightness percentage.
#'
#' @return Drain current in mA.
#' @export
AdjustDrainCurrent <- function(brightness) {
  Id <- (brightness / 100) * 20
  return(Id)
}

#' Apply Brightness to the Screen
#'
#' Simulates screen driver control.
#'
#' @param brightness Brightness percentage.
#'
#' @return Prints the applied brightness.
#' @export
SetScreenBrightness <- function(brightness) {
  message(paste("Brightness applied:", round(brightness, 1), "%"))
}

#' Smooth Screen Brightness Transition
#'
#' Creates a soft brightness change instead of an abrupt jump.
#'
#' @param old_brightness Previous brightness.
#' @param new_brightness New brightness target.
#'
#' @return Gradually applies brightness steps.
#' @export
SmoothTransition <- function(old_brightness, new_brightness) {
  steps <- seq(old_brightness, new_brightness, length.out = 10)
  
  for (b in steps) {
    Sys.sleep(0.05)
    SetScreenBrightness(b)
  }
}

#' Limit Power Consumption
#'
#' Ensures the drain current does not exceed safe thresholds.
#'
#' @param Id Drain current in mA.
#'
#' @return Limited drain current (max 15 mA).
#' @export
LimitPowerConsumption <- function(Id) {
  Id_limited <- min(Id, 15)
  return(Id_limited)
}
#--------------------------------------
# BATTERY MANAGEMENT SYSTEM
#---------------------------------

#' Read Battery Level
#'
#' Simulates reading battery level.
#'
#' @return Battery percentage between 5 and 100.
#' @export
ReadBatteryLevel <- function() {
  level <- runif(1, min = 5, max = 100)
  return(level)
}

#' Read Battery Voltage
#'
#' Reads simulated battery voltage between 3.2 and 4.2 V.
#'
#' @return Numeric voltage value.
#' @export
ReadBatteryVoltage <- function() {
  voltage <- runif(1, min = 3.2, max = 4.2)
  return(voltage)
}

#' Monitor Battery Temperature
#'
#' Simulates temperature measurement.
#'
#' @return Temperature in Celsius.
#' @export
TemperatureMonitoring <- function() {
  temp <- runif(1, min = 20, max = 50)
  return(temp)
}

#' Determine Battery Charging State
#'
#' Uses voltage and level to determine if the battery is full,
#' low, or still charging.
#'
#' @param level Battery percentage.
#' @param voltage Battery voltage.
#'
#' @return Character string: "Full", "Low", or "Charging".
#' @export
CheckChargingState <- function(level, voltage) {
  if (voltage >= 4.2 || level >= 100) {
    return("Full")
  } else if (level <= 20) {
    return("Low")
  } else {
    return("Charging")
  }
}

#' Control Drain Current During Charging
#'
#' Calculates the charging current based on battery level and
#' temperature conditions. High temperature reduces current.
#'
#' @param level Battery percentage.
#' @param temp Temperature in Celsius.
#'
#' @return Charging current in Amperes.
#' @export
ControlDrainCurrent <- function(level, temp) {
  Id <- (1 - level / 100) * 1.5
  
  if (temp > 40) {
    Id <- Id * 0.5
  }
  
  return(Id)
}

#' Limit Charging Current
#'
#' Ensures charging current does not exceed 1 A.
#'
#' @param Id Charging current.
#'
#' @return Limited charging current.
#' @export
ChargeLimiting <- function(Id) {
  Id_limited <- min(Id, 1.0)
  return(Id_limited)
}

#' Overcharge Protection
#'
#' Stops charging when battery is full.
#'
#' @param voltage Battery voltage.
#' @param Id Charging current.
#'
#' @return Zero or safe charging current.
#' @export
OverChargeProtection <- function(voltage, Id) {
  if (voltage >= 4.2) {
    return(0)
  }
  return(Id)
}

#' Over-Discharge Protection
#'
#' Detects deep discharge and blocks usage.
#'
#' @param voltage Battery voltage.
#'
#' @return TRUE if protection should activate.
#' @export
OverDischargeProtection <- function(voltage) {
  if (voltage <= 3.0) {
    return(TRUE)
  }
  return(FALSE)
}