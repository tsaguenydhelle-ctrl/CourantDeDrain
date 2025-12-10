#-----------------------------------------------------------
# Simulation and Visualization: Drain Current vs Battery Voltage
#  Battery management / MOSFET drain current
#-----------------------------------------------------------

#' Read Battery Level
#'
#' Simulates reading the battery level (%)
#'
#' @return Numeric value between 5 and 100 (%)
#' @examples
#' ReadBatteryLevel()
ReadBatteryLevel <- function() {
  runif(1, min = 5, max = 100)
}

#' Compute Battery Voltage from Level
#'
#' Calculates battery voltage based on battery level
#'
#' @param level Battery level in percent (%)
#'
#' @return Battery voltage in volts (V)
#' @examples
#' ReadBatteryVoltage(50)
ReadBatteryVoltage <- function(level) {
  voltage <- 3.0 + (level / 100) * 1.2  # 3.0V to 4.2V
  return(voltage)
}

#' Monitor Battery Temperature
#'
#' Simulates reading battery temperature
#'
#' @return Temperature in Celsius
#' @examples
#' TemperatureMonitoring()
TemperatureMonitoring <- function() {
  runif(1, min = 20, max = 40)
}

#' Calculate Drain Current (Id)
#'
#' Computes MOSFET drain current based on battery level and temperature
#'
#' @param level Battery level (%)
#' @param temp Temperature (°C)
#'
#' @return Drain current Id in amperes (A)
#' @examples
#' ControlDrainCurrent(50, 30)
ControlDrainCurrent <- function(level, temp) {
  Id <- (1 - level / 100) * 1.5
  if(temp > 40) Id <- Id * 0.5
  return(Id)
}

#' Limit Drain Current
#'
#' Limits the drain current to a maximum safe value
#'
#' @param Id Drain current (A)
#'
#' @return Limited drain current (A)
#' @examples
#' ChargeLimiting(1.3)
ChargeLimiting <- function(Id) {
  min(Id, 1.0)
}

#' Overcharge Protection
#'
#' Protects the battery by cutting off current if voltage exceeds max
#'
#' @param voltage Battery voltage (V)
#' @param Id Drain current (A)
#'
#' @return Drain current (A) or 0 if overcharge
#' @examples
#' OverChargeProtection(4.25, 0.8)
OverChargeProtection <- function(voltage, Id) {
  if(voltage >= 4.2) return(0)
  return(Id)
}

#-----------------------------------------------------------
# Simulation: Drain Current vs Battery Voltage
#-----------------------------------------------------------

levels <- seq(0, 100, by = 1)   # Battery level from 0 to 100%
voltages <- numeric(length(levels))
currents <- numeric(length(levels))

for(i in seq_along(levels)) {
  level <- levels[i]
  temp <- TemperatureMonitoring()

  voltage <- ReadBatteryVoltage(level)
  Id <- ControlDrainCurrent(level, temp)
  Id <- ChargeLimiting(Id)
  Id <- OverChargeProtection(voltage, Id)

  voltages[i] <- voltage
  currents[i] <- Id
}

#-----------------------------------------------------------
# Visualization: Current vs Voltage
#-----------------------------------------------------------

plot(voltages, currents, type = "l", col = "blue", lwd = 2,
     xlab = "Battery Voltage (V)",
     ylab = "Drain Current Id (A)",
     main = "Drain Current vs Battery Voltage")
grid()
points(voltages, currents, pch = 19, col = "red")
