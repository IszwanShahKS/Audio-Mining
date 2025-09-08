#####################################
# Project 2 : Task 2 : Audio Mining #
#####################################

###################################
# Install Packages & Load Library #
###################################

install.packages('tuneR') 
install.packages('seewave')
install.packages('rpanel')
library(tuneR)
library(seewave)
library(rpanel)

##############
# Load Audio #
##############

koala <- readWave("Koala.wav") #stereo

peacock <- readWave("Peacock.wav") #stereo

tiger <- readWave("Tiger.wav") #stereo

mlion <- readWave("Mountain Lion.wav") #stereo

###########################
# Convert To Mono Channel #
###########################

koala.mono <- mono(koala, max("left","right"))

peacock.mono <- mono(peacock, max("left","right"))

tiger.mono <- mono(tiger, max("left","right"))

mlion.mono <- mono(mlion, max("left","right"))

##############
# Plot Audio #
##############

windows(10,10)
par(mfrow = c(4,1))

plot(koala.mono, main = "Koala", col = "darkgreen")

plot(peacock.mono, main = "Peacock", col = "violetred")

plot(tiger.mono, main = "Tiger", col = "darkred")

plot(mlion.mono, main = "Mountain Lion", col = "orangered")

###################################
# Plot Audio Using Timer Function #
###################################

#1. Koala
#1(a) Check audio sample rate
koala.mono@samp.rate # sample rate @ 44100

#1(b) Plot audio
windows(10,10)
koala.timer <- timer(koala.mono,
                     f=44100,
                     threshold=5,
                     msmooth=c(100,0),
                     main = "Audio Activity Detection For Koala (100ms, Threshold = 5)",
                     col = "darkgreen")

#1(c) Create dataframe
koala.timer.df <- data.frame(start = koala.timer$s.start,
                             end = koala.timer$s.end)

#2. Peacock
#2(a) Check audio sample rate
peacock.mono@samp.rate # sample rate @ 44100

#2(b) Plot audio
windows(10,10)
peacock.timer <- timer(peacock.mono,
                     f=44100,
                     threshold=10,
                     msmooth=c(100,0),
                     main = "Audio Activity Detection For Peacock(100ms, Threshold = 10)",
                     col = "violetred")

#2(c) Create dataframe
peacock.timer.df <- data.frame(start = peacock.timer$s.start,
                             end = peacock.timer$s.end)

#3. Tiger
#3(a) Check audio sample rate
tiger.mono@samp.rate # sample rate @ 44100

#3(b) Plot audio
windows(10,10)
tiger.timer <- timer(tiger.mono,
                       f=44100,
                       threshold=5,
                       msmooth=c(100,0),
                       main = "Audio Activity Detection For Tiger (100ms, Threshold = 5)",
                       col = "darkred")

#3(c) Create dataframe
tiger.timer.df <- data.frame(start = tiger.timer$s.start,
                               end = tiger.timer$s.end)

#4. Mountain Lion
#4(a) Check audio sample rate
mlion.mono@samp.rate # sample rate @ 44100

#4(b) Plot audio
windows(10,10)
mlion.timer <- timer(mlion.mono,
                     f=44100,
                     threshold=5,
                     msmooth=c(100,0),
                     main = "Audio Activity Detection For Mountain Lion (100ms, Threshold = 5)",
                     col = "orangered")

#4(c) Create dataframe
mlion.timer.df <- data.frame(start = mlion.timer$s.start,
                             end = mlion.timer$s.end)


###############################################################
# Analyze Short-Time Fourier Transform (STFT) Via Spectrogram #
###############################################################

#1. Koala
windows(10,10)
spectro(koala.mono, f = 44100, main = "Spectrogram - Koala")

#2. Peacock
windows(10,10)
spectro(peacock.mono, f = 44100, main = "Spectrogram - Peacock")

#3. Tiger
windows(10,10)
spectro(tiger.mono, f = 44100, main = "Spectrogram - Tiger")

#4. Mountain Lion
windows(10,10)
spectro(mlion.mono, f = 44100, main = "Spectrogram - Mountain Lion")

############################
# Analyze Average Spectrum #
############################

#1. Koala
windows(10,10)
meanspec(koala.mono, f = 44100, col = "darkgreen",
         main = "Average Spectrum - Koala")

#2. Peacock
windows(10,10)
meanspec(peacock.mono, f = 44100, col = "violetred",
         main = "Average Spectrum - Peacock")

#3. Tiger
windows(10,10)
meanspec(tiger.mono, f = 44100, col = "darkred",
         main = "Average Spectrum - Tiger")

#4. Mountain Lion
windows(10,10)
meanspec(mlion.mono, f = 44100, col = "orangered",
         main = "Average Spectrum - Mountain Lion")

######################################
# Analyze FFT Via Frequency Spectrum #
######################################

# plot frequency spectrum function
plot.frequency.spectrum <- function(X.k, Fs, xlimits=NULL, main, col) {
  N <- length(X.k)
  freq.axis <- (0:(N-1)) * Fs / N
  amplitude <- Mod(X.k)
  amplitude[2:(N-1)] <- 2 * amplitude[2:(N-1)]
  
  plot.data <- data.frame(freq = freq.axis, amp = amplitude)
  
  if (is.null(xlimits)) {
    xlimits <- c(0, Fs / 2)
  }
  
  plot(plot.data$freq, plot.data$amp, type="h", lwd=2, col=col, main=main,
       xlab="Frequency (Hz)", ylab="Strength", xlim=xlimits, ylim=c(0, max(plot.data$amp)))
}

#1. Koala
windows(10,10)
par(mfrow = c(1,2))
plot.frequency.spectrum(fft(koala.mono@left), 44100, 
                        main = "Frequency Spectrum - Koala",
                        col = "darkgreen")

plot.frequency.spectrum(fft(koala.mono@left), 44100, xlimits = c(0, 5000), 
                        main = "Frequency Spectrum - Koala [1:5000]",
                        col = "darkgreen")

#2. Peacock
windows(10,10)
par(mfrow = c(1,2))
plot.frequency.spectrum(fft(peacock.mono@left), 44100,
                        main = "Frequency Spectrum - Peacock",
                        col = "violetred")

plot.frequency.spectrum(fft(peacock.mono@left), 44100, xlimits = c(0, 5000),
                        main = "Frequency Spectrum - Peacock [1:5000]",
                        col = "violetred")

#3. Tiger
windows(10,10)
par(mfrow = c(1,2))
plot.frequency.spectrum(fft(tiger.mono@left), 44100,
                        main = "Frequency Spectrum - Tiger",
                        col = "darkred")

plot.frequency.spectrum(fft(tiger.mono@left), 44100, xlimits = c(0, 5000),
                        main = "Frequency Spectrum - Tiger [1:5000]",
                        col = "darkred")

#4. Mountain Lion
windows(10,10)
par(mfrow = c(1,2))
plot.frequency.spectrum(fft(mlion.mono@left), 44100,
                        main = "Frequency Spectrum - Mountain Lion",
                        col = "orangered")

plot.frequency.spectrum(fft(mlion.mono@left), 44100, xlimits = c(0, 5000),
                        main = "Frequency Spectrum - Mountain Lion [1:5000]",
                        col = "orangered")
