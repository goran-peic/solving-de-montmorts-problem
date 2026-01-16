################################################################
# Hwang and Blitzstein. 2022. Introduction to Probability (25) #
# Example 1.6.4 de Montmort's Matching Problem                 #
# Approximating the Solution via Simulation in R               #
################################################################

rm(list=ls())
library(ggplot2)
rootDir <- "F:/Downloads" # Set root directory to your local path.

deck_size = 50 # Default deck_size is set at 50.
sample_size = 20000 # Default sample_size is 20000.
actual_deck <- guess_deck <- outcome <- outcomes <- NULL
n_sub = 1

for (n_sub in seq(deck_size)) {
	outcome = NULL
	for (j in 1:sample_size) { 
		  actual_deck <- sample(n_sub)
		  guess_deck <- sample(n_sub)
		  outcome <- c(outcome, any(actual_deck==guess_deck))
		}
	outcomes <- c(outcomes, sum(outcome)/sample_size)
	}

dat <- data.frame(deck_size=seq(deck_size), prob=outcomes)
some_plot <- ggplot(data=dat, aes(x=deck_size, y=prob)) + 
	   		 geom_line(color="black") + 
	   		 geom_point() +
		     geom_hline(yintercept=mean(dat$prob[-c(1:2)]), color="red") +
		     xlab("Deck Size") + ylab("Probability") + theme_gray() + 
		     geom_text(label=paste("Mean", round(mean(dat$prob[-c(1:2)]), 4), sep=" = "), 
		     	 	   x=round(n/2), 
		     	 	   y=0.1+mean(dat$prob), 
		     	       size=5) +
		     geom_text(label=paste("1-(1/e)", round(1-1/exp(1), 4), sep=" = "), 
		     	 	   x=round(n/2), 
		     	 	   y=0.05+mean(dat$prob), 
		     	 	   size=5) +
		     ggtitle("De Montmort's Matching Problem", 
		     		subtitle="Approximate Solution via Simulation") +
		     theme(plot.title=element_text(hjust=0.5),
		     	   plot.subtitle=element_text(hjust = 0.5))

ggsave(paste(rootDir, "Game.pdf", sep="/"), some_plot)
print(some_plot)
dev.off()