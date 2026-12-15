library(plot3D)
library(readr)

treats_dave <- read_csv("treats_dave.csv")

treats_dave <- treats_dave[which(treats_dave$Block == 1), ]
treats_dave <- aggregate(treats_dave, list(treats_dave$Sc, treats_dave$Hm, treats_dave$Bb), mean)[, c(5:8)]


z <- matrix(rep(c(10000, 4000, 1000, 400, 100), 4), 5, 4)

z1 <- log10(z)
z1[, 3] <- log10(z)[, 3] * 0.95
z1[, 2] <- log10(z)[, 3] * 0.80
z1[, 1] <- log10(z)[, 3] * 0.66

z2 <- log10(z)
z2[, 3] <- log10(z)[, 3] * 0.9
z2[, 2] <- log10(z)[, 3] * 0.6
z2[, 1] <- log10(z)[, 3] * 0.33


par(mfrow = c(1, 3))

hist3D(x = seq(1, 8, length.out = 5), y = seq(1, 7, length.out = 4), log10(z), bty = "g", phi = 1, theta = 57,
       col = "gold", border = "black", shade = 0.2, ltheta = 90, zlim = c(0, 4.2), expand = 0.7,
       space = 0.6, ticktype = "detailed", facets = TRUE, opaque.top = TRUE, yant = "n")

hist3D(x = seq(1, 8, length.out = 5), y = seq(1, 7, length.out = 4), z1, phi = 20,
       col = "darkgreen", border = "black", shade = 0.2, ltheta = 90,
       space = 0.6, add = TRUE)

hist3D(x = seq(1, 8, length.out = 5), y = seq(1, 7, length.out = 4), z2, phi = 20,
       col = "#0078B0", border = "black", shade = 0.2, ltheta = 90,
       space = 0.6, add = TRUE)


hist3D(x = seq(1, 8, length.out = 5), y = seq(1, 7, length.out = 4), log10(z), bty = "g", phi = 1, theta = 57,
       col = "#0078B0", border = "black", shade = 0.2, ltheta = 90, zlim = c(0, 4.2), expand = 0.7,
       space = 0.6, ticktype = "detailed", facets = TRUE, opaque.top = TRUE, yant = "n")

hist3D(x = seq(1, 8, length.out = 5), y = seq(1, 7, length.out = 4), z1, phi = 20,
       col = "gold", border = "black", shade = 0.2, ltheta = 90,
       space = 0.6, add = TRUE)

hist3D(x = seq(1, 8, length.out = 5), y = seq(1, 7, length.out = 4), z2, phi = 20,
       col = "darkgreen", border = "black", shade = 0.2, ltheta = 90,
       space = 0.6, add = TRUE)



hist3D(x = seq(1, 8, length.out = 5), y = seq(1, 7, length.out = 4), log10(z), bty = "g", phi = 1, theta = 57,
       col = "#0078B0", border = "black", shade = 0.2, ltheta = 90, zlim = c(0, 4.2), expand = 0.7,
       space = 0.6, ticktype = "detailed", facets = TRUE, opaque.top = TRUE, yant = "n")

hist3D(x = seq(1, 8, length.out = 5), y = seq(1, 7, length.out = 4), z1, phi = 20,
       col = "darkgreen", border = "black", shade = 0.2, ltheta = 90,
       space = 0.6, add = TRUE)

hist3D(x = seq(1, 8, length.out = 5), y = seq(1, 7, length.out = 4), z2, phi = 20,
       col = "gold", border = "black", shade = 0.2, ltheta = 90,
       space = 0.6, add = TRUE)






zBlu <- matrix(rep(c(10000, 4000, 1000, 400, 100), 10), 5, 10)

zCh <- zBlu
zCh[, c(1:8, 10)] <- NA

zCOR <- zBlu
zCOR[, c(1, 3:4, 6, 7, 9, 10)] <- NA


zCh1 <- matrix(NA, 5, 10)

zCh1[, 5] <- c(9500, 3800, 950, 380, 95)
zCh1[, 6] <- c(9500, 3800, 950, 380, 95)

zCh1[, 2] <- c(8000, 3200, 800, 320, 80)
zCh1[, 3] <- c(8000, 3200, 800, 320, 80)

zCh1[, 1] <- c(6666, 2666, 666, 266, 66)




zCOR1 <- matrix(NA, 5, 10)

zCOR1[, 7] <- c(9500, 3800, 950, 380, 95)
zCOR1[, 4] <- c(8000, 3200, 800, 320, 80)

zCOR1[, 1] <- c(3333, 1333, 333, 133, 33)







zCh2 <- matrix(NA, 5, 10)

zCh2[, 7] <- c(9000, 3600, 900, 360, 90)
zCh2[, 4] <- c(6000, 2400, 600, 240, 60)


zCOR2 <- matrix(NA, 5, 10)

zCOR2[, 6] <- c(9000, 3600, 900, 360, 90)
zCOR2[, 3] <- c(6000, 2400, 600, 240, 60)




zBlu2 <- matrix(NA, 5, 10)

zBlu2[, 5] <- c(9000, 3600, 900, 360, 90)
zBlu2[, 2] <- c(6000, 2400, 600, 240, 60)






hist3D(x = seq(1, 8, length.out = 5), y = seq(1, 20, length.out = 10), (zBlu), bty = "g", phi = 5, theta = 70,
       border = "black", shade = 0.2, ltheta = 90, col = "#0078B0",
       space = 0.4, ticktype = "detailed", facets = TRUE, opaque.top = TRUE, zlim = c(0, 10500), ylim = c(0, 30))

hist3D(x = seq(1, 8, length.out = 5), y = seq(1, 20, length.out = 10), zCh, bty = "g", phi = 1, theta = 30,
       border = "black", shade = 0.2, ltheta = 90, col = "chocolate",
       space = 0.4, add = TRUE)

hist3D(x = seq(1, 8, length.out = 5), y = seq(1, 20, length.out = 10), zCOR, bty = "g", phi = 1, theta = 30,
       border = "black", shade = 0.2, ltheta = 90, col = "coral3",
       space = 0.4, add = TRUE)


hist3D(x = seq(1, 8, length.out = 5), y = seq(1, 20, length.out = 10), (zCh1), phi = 20,
       col = "chocolate", border = "black", shade = 0.2, ltheta = 90,
       space = 0.4, add = TRUE)

hist3D(x = seq(1, 8, length.out = 5), y = seq(1, 20, length.out = 10), (zCOR1), phi = 20,
       col = "coral3", border = "black", shade = 0.2, ltheta = 90,
       space = 0.4, add = TRUE)


hist3D(x = seq(1, 8, length.out = 5), y = seq(1, 20, length.out = 10), (zCh2), phi = 20,
       col = "chocolate", border = "black", shade = 0.2, ltheta = 90,
       space = 0.4, add = TRUE)

hist3D(x = seq(1, 8, length.out = 5), y = seq(1, 20, length.out = 10), (zCOR2), phi = 20,
       col = "coral3", border = "black", shade = 0.2, ltheta = 90,
       space = 0.4, add = TRUE)

hist3D(x = seq(1, 8, length.out = 5), y = seq(1, 20, length.out = 10), (zBlu2), phi = 20,
       col = "#0078B0", border = "black", shade = 0.2, ltheta = 90,
       space = 0.4, add = TRUE)











zBluN <- matrix(NA, 5, 13)
zBluN[, c(1, 3:5, 7:9, 11:13)] <- c(10000, 4000, 1000, 400, 100)


zCh <- zBluN
zCh[, c(1:10, 11, 13)] <- NA

zCOR <- zBluN
zCOR[, c(1, 4:5, 8, 9, 12, 13)] <- NA


zCh1 <- matrix(NA, 5, 13)

zCh1[, 7] <- c(9500, 3800, 950, 380, 95)
zCh1[, 8] <- c(9500, 3800, 950, 380, 95)

zCh1[, 3] <- c(8000, 3200, 800, 320, 80)
zCh1[, 4] <- c(8000, 3200, 800, 320, 80)

zCh1[, 1] <- c(6666, 2666, 666, 266, 66)




zCOR1 <- matrix(NA, 5, 13)

zCOR1[, 9] <- c(9500, 3800, 950, 380, 95)
zCOR1[, 5] <- c(8000, 3200, 800, 320, 80)

zCOR1[, 1] <- c(3333, 1333, 333, 133, 33)







zCh2 <- matrix(NA, 5, 13)

zCh2[, 9] <- c(9000, 3600, 900, 360, 90)
zCh2[, 5] <- c(6000, 2400, 600, 240, 60)


zCOR2 <- matrix(NA, 5, 13)

zCOR2[, 8] <- c(9000, 3600, 900, 360, 90)
zCOR2[, 4] <- c(6000, 2400, 600, 240, 60)




zBlu2 <- matrix(NA, 5, 13)

zBlu2[, 7] <- c(9000, 3600, 900, 360, 90)
zBlu2[, 3] <- c(6000, 2400, 600, 240, 60)








hist3D(x = seq(1, 8, length.out = 5), y = seq(1, 20, length.out = 13), (zBluN), bty = "g", phi = 0, theta = 65,
       border = "black", shade = 0.2, ltheta = 90, col = "#0078B0",
       space = 0.2, ticktype = "detailed", facets = TRUE, opaque.top = TRUE, zlim = c(0, 10500), ylim = c(0, 20))


hist3D(x = seq(1, 8, length.out = 5), y = seq(1, 20, length.out = 13), zCh, bty = "g", phi = 1, theta = 30,
       border = "black", shade = 0.2, ltheta = 90, col = "darkgreen",
       space = 0.2, add = TRUE)

hist3D(x = seq(1, 8, length.out = 5), y = seq(1, 20, length.out = 13), zCOR, bty = "g", phi = 1, theta = 30,
       border = "black", shade = 0.2, ltheta = 90, col = "gold",
       space = 0.2, add = TRUE)


hist3D(x = seq(1, 8, length.out = 5), y = seq(1, 20, length.out = 13), (zCh1), phi = 20,
       col = "darkgreen", border = "black", shade = 0.2, ltheta = 90,
       space = 0.2, add = TRUE)

hist3D(x = seq(1, 8, length.out = 5), y = seq(1, 20, length.out = 13), (zCOR1), phi = 20,
       col = "gold", border = "black", shade = 0.2, ltheta = 90,
       space = 0.2, add = TRUE)


hist3D(x = seq(1, 8, length.out = 5), y = seq(1, 20, length.out = 13), (zCh2), phi = 20,
       col = "darkgreen", border = "black", shade = 0.2, ltheta = 90,
       space = 0.2, add = TRUE)

hist3D(x = seq(1, 8, length.out = 5), y = seq(1, 20, length.out = 13), (zCOR2), phi = 20,
       col = "gold", border = "black", shade = 0.2, ltheta = 90,
       space = 0.2, add = TRUE)

hist3D(x = seq(1, 8, length.out = 5), y = seq(1, 20, length.out = 13), (zBlu2), phi = 20,
       col = "#0078B0", border = "black", shade = 0.2, ltheta = 90,
       space = 0.2, add = TRUE)


##############


zBluNA <- cbind(zBluN, zBluN[, 13], zBluN[, 13], zBluN[, 13]) 
zBluNA[, c(11, 12, 13)] <- NA

zBluNA <- cbind(zBluNA[, c(1, 2)], zBluNA[, 2], zBluNA[, c(3, 4, 5)], zBluNA[, 2], zBluNA[, 2], zBluNA[, c(7:16)])



zChA <- cbind(zCh[, c(1:5)], zCh)




zCORA <- matrix(NA, 5, 18)
zCORA[, c(4, 9, 16)] <- zCOR[, 3]





zCh1A <- matrix(NA, 5, 18)

zCh1A[, 9] <- log10(zBluN)[,1] * 0.95
zCh1A[, 10] <- log10(zBluN)[,1] * 0.95

zCh1A[, 4] <- log10(zBluN)[,1] * 0.8
zCh1A[, 5] <- log10(zBluN)[,1] * 0.8

zCh1A[, 1] <- log10(zBluN)[,1] * 0.66





zCOR1A <- matrix(NA, 5, 18)

zCOR1A[, 11] <- log10(zBluN)[,1] * 0.95
zCOR1A[, 6] <- log10(zBluN)[,1] * 0.8

zCOR1A[, 1] <- log10(zBluN)[,1] * 0.33





zCh2A <- matrix(NA, 5, 18)

zCh2A[, 11] <- log10(zBluN)[,1] * 0.9
zCh2A[, 6] <- log10(zBluN)[,1] * 0.6



zCOR2A <- matrix(NA, 5, 18)

zCOR2A[, 10] <- log10(zBluN)[,1] * 0.9
zCOR2A[, 5] <- log10(zBluN)[,1] * 0.6





zBlu2A <- matrix(NA, 5, 18)

zBlu2A[, 9] <- log10(zBluN)[,1] * 0.9
zBlu2A[, 4] <- log10(zBluN)[,1] * 0.6











par(mar = c(5, 1, 3, 1))

hist3D(x = seq(1, 8, length.out = 5), y = seq(1, 25, length.out = 18), log10(zBluNA), bty = "g", phi = 5, theta = 69,
       border = "black", shade = 0.2, ltheta = 90, col = "#0078B0",
       space = 0.4, ticktype = "detailed", facets = TRUE, opaque.top = TRUE, ylim = c(0, 25), zlim = c(0, 4.2), expand = 0.4)


hist3D(x = seq(1, 8, length.out = 5), y = seq(1, 25, length.out = 18), log10(zChA), bty = "g",
       border = "black", shade = 0.2, ltheta = 90, col = "darkgreen",
       space = 0.4, add = TRUE)

hist3D(x = seq(1, 8, length.out = 5), y = seq(1, 25, length.out = 18), log10(zCORA), bty = "g",
       border = "black", shade = 0.2, ltheta = 90, col = "gold",
       space = 0.4, add = TRUE)


hist3D(x = seq(1, 8, length.out = 5), y = seq(1, 25, length.out = 18), zCh1A, phi = 20,
       col = "darkgreen", border = "black", shade = 0.2, ltheta = 90,
       space = 0.4, add = TRUE)

hist3D(x = seq(1, 8, length.out = 5), y = seq(1, 25, length.out = 18), zCOR1A, phi = 20,
       col = "gold", border = "black", shade = 0.2, ltheta = 90,
       space = 0.4, add = TRUE)


hist3D(x = seq(1, 8, length.out = 5), y = seq(1, 25, length.out = 18), zCh2A, phi = 20,
       col = "darkgreen", border = "black", shade = 0.2, ltheta = 90,
       space = 0.4, add = TRUE)

hist3D(x = seq(1, 8, length.out = 5), y = seq(1, 25, length.out = 18), zCOR2A, phi = 20,
       col = "gold", border = "black", shade = 0.2, ltheta = 90,
       space = 0.4, add = TRUE)

hist3D(x = seq(1, 8, length.out = 5), y = seq(1, 25, length.out = 18), zBlu2A, phi = 20,
       col = "#0078B0", border = "black", shade = 0.2, ltheta = 90,
       space = 0.4, add = TRUE)





