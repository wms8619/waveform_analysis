# --- 1. Install and Load Required Packages ---
# You only need to run install.packages() once per computer.
# install.packages(c("tidyverse", "signal", "plotly"))

library(tidyverse) # For data manipulation and ggplot2
library(signal)    # For signal processing functions (like FFT)
library(plotly)    # For interactive visualization

# --- 2. Data Loading and Inspection ---

# IMPORTANT: Ensure your cleaned file is named 'cleaned_waveform_data.csv' 
# and is in your RStudio working directory.
df <- read_csv("cleaned_waveform_data_rev0.csv") 

# Check the data structure to ensure 'Time_s' and 'Voltage_V' are numeric
print(head(df))
print(str(df))

# --- 3. Initial Waveform Visualization (ggplot2) ---

p_waveform <- ggplot(df, aes(x = Time_s, y = Voltage_V)) +
  geom_line(color = "darkblue", linewidth = 0.5) +
  labs(
    title = "Raw Waveform Data (Time Domain)",
    x = "Time (s)",
    y = "Voltage (V)"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"))

print(p_waveform)

# --- 4. Frequency Domain Analysis (FFT) ---

# A. Calculate Sampling Frequency (Fs) - Added check for uniform time step
time_vector <- df$Time_s
N <- length(time_vector)

# Robustly calculate the time difference (delta_t)
delta_t_vec <- diff(time_vector)
delta_t <- delta_t_vec[1] 

# Robustness check: Ensure time step is uniform before proceeding
if (sd(delta_t_vec) > 1e-9) { # Check if standard deviation of time steps is negligible
  warning("Warning: Time steps are not uniform. FFT results may be inaccurate.")
}

Fs <- 1 / delta_t
print(paste("Sampling Frequency (Fs):", round(Fs), "Hz"))

# B. Calculate the Fast Fourier Transform (FFT)
fft_result <- fft(df$Voltage_V)

# C. Calculate the magnitude (power spectrum) and normalize
# Only consider the first half of the spectrum (up to the Nyquist frequency)
magnitude <- abs(fft_result[1:(N/2)]) / N
magnitude[1] <- 0 # Set DC component (mean voltage) to zero

# D. Create the Frequency Vector
f_vector <- seq(0, Fs/2, length.out = N/2)

# E. Create a DataFrame for the frequency spectrum
df_fft <- tibble(
  Frequency_Hz = f_vector,
  Magnitude = magnitude
)

# --- 5. Frequency Spectrum Visualization (ggplot2) ---

# Find the dominant frequency for annotation
dominant_freq <- df_fft %>%
  filter(Magnitude == max(Magnitude)) %>%
  pull(Frequency_Hz)

p_fft <- ggplot(df_fft, aes(x = Frequency_Hz, y = Magnitude)) +
  geom_line(color = "darkred", linewidth = 0.5) +
  geom_vline(xintercept = dominant_freq, linetype = "dashed", color = "red") +
  annotate("text", x = dominant_freq + (Fs/2 / 50), y = max(df_fft$Magnitude) * 0.9, # Adjusted x position relative to Fs
           label = paste0("Dominant Freq: ", round(dominant_freq, 2), " Hz"),
           color = "red", size = 4) +
  labs(
    title = "Frequency Spectrum (FFT)",
    x = "Frequency (Hz)",
    y = "Magnitude (V)"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold")) +
  xlim(0, Fs/2 / 5) # Zoom in on lower frequencies for clarity

print(p_fft)

# --- 6. Interactive Waveform Plot (plotly) ---

# FIX: Use two-step assignment to reliably apply layout()
p_interactive <- ggplotly(p_waveform) 
p_interactive <- p_interactive %>%
  layout(title = list(text = "Interactive Waveform Analysis"))

print(p_interactive)

# ----------------------------------------------------------------------

# --- 7. Interactive Frequency Plot (plotly) ---

# FIX: Use two-step assignment to reliably apply layout()
p_interactive_fft <- ggplotly(p_fft)
p_interactive_fft <- p_interactive_fft %>%
  layout(title = list(text = "Interactive Frequency Spectrum"))

print(p_interactive_fft)
