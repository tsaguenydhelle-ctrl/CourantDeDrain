#----------------------------------------------------------
# MOSFET Drain Current & Battery Management
#-----------------------------------------------------------

#' Read Battery Level
#'
#' Simulates reading the battery level (%) of a battery.
#'
#' @return Numeric value between 5 and 100 (%)
#' @examples
#' ReadBatteryLevel()
#' @export
ReadBatteryLevel <- function() {
  runif(1, min = 5, max = 100)
}

#' Compute Battery Voltage from Level
#'
#' Calculates the battery voltage (V) based on the battery level (%).
#'
#' @param level Battery level in percent (%)
#' @return Battery voltage in volts (V)
#' @examples
#' ReadBatteryVoltage(50)
#' @export
ReadBatteryVoltage <- function(level) {
  voltage <- 3.0 + (level / 100) * 1.2  # 3.0V to 4.2V
  return(voltage)
}

#' Monitor Battery Temperature
#'
#' Simulates battery temperature in degrees Celsius.
#'
#' @return Temperature in Celsius (°C)
#' @examples
#' TemperatureMonitoring()
#' @export
TemperatureMonitoring <- function() {
  runif(1, min = 20, max = 40)
}

#' Calculate Drain Current (Id)
#'
#' Computes the MOSFET drain current based on battery level and temperature.
#'
#' @param level Battery level (%)
#' @param temp Temperature (°C)
#' @return Drain current Id in amperes (A)
#' @examples
#' ControlDrainCurrent(50, 30)
#' @export
ControlDrainCurrent <- function(level, temp) {
  Id <- (1 - level / 100) * 1.5
  if(temp > 40) Id <- Id * 0.5
  return(Id)
}

#' Limit Drain Current
#'
#' Limits the drain current to a safe maximum.
#'
#' @param Id Drain current (A)
#' @return Limited drain current (A)
#' @examples
#' ChargeLimiting(1.3)
#' @export
ChargeLimiting <- function(Id) {
  min(Id, 1.0)
}

#' Overcharge Protection
#'
#' Protects the battery by cutting off current if voltage exceeds 4.2V.
#'
#' @param voltage Battery voltage (V)
#' @param Id Drain current (A)
#' @return Drain current (A) or 0 if overcharged
#' @examples
#' OverChargeProtection(4.25, 0.8)
#' @export
OverChargeProtection <- function(voltage, Id) {
  if(voltage >= 4.2) return(0)
  return(Id)
}

#' Plot Drain Current vs Battery Voltage
#'
#' Simulates and plots the evolution of drain current as a function of battery voltage.
#'
#' @return Plot showing Drain Current (A) vs Battery Voltage (V)
#' @examples
#' plot_Id_vs_voltage()
#' @export
plot_Id_vs_voltage <- function() {
  levels <- seq(0, 100, by = 1)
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

  plot(voltages, currents, type = "l", col = "blue", lwd = 2,
       xlab = "Battery Voltage (V)",
       ylab = "Drain Current Id (A)",
       main = "Drain Current vs Battery Voltage")
  grid()
  points(voltages, currents, pch = 19, col = "red")
}
