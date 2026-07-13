# Histogram example

dir.create("figures", showWarnings = FALSE)

set.seed(101)

x1 <- c(
  rnorm(50, mean = -1.2, sd = 0.55),
  rnorm(100, mean = 1, sd = 0.75)
)

pdf("figures/slide1_histogram_kde.pdf",
    width = 8, height = 5.5)

par(mar = c(7, 4, 4, 9.1), xpd = TRUE)

hist(
  x1,
  probability = TRUE,
  breaks = 15,
  border = "black",
  col = rgb(0, 0, 1, 0.3),  
  main = " ",
  xlab = expression(x),
  ylab = "Density"
)

hist(
  x1,
  probability = TRUE,
  breaks = 5,
  border = "black",
  col = rgb(1, 0, 0, 0.5),   # transparent red
  add = TRUE
)


# Kernel density estimate
lines(
  density(x1, kernel = "gaussian", bw = "nrd0"),
  lwd = 3
)

rug(x1)

legend(
  "topright",
  inset = c(-0.35, 0),
  legend = c("Histogram (10 bins)", "Histogram (20 bins)", "Kernel density estimate"),
  fill = c(rgb(1, 0, 0, 0.5), rgb(0, 0, 1, 0.3), NA),
  border = c("black", "black", NA),
  lty = c(NA, NA, 1),
  lwd = c(NA, NA, 3),
  bty = "n"
)

dev.off()








# Kernel average example


set.seed(1)

# Simulate six observations from two groups
x2 <- c(
  rnorm(2, mean = -1.8, sd = 0.45),
  rnorm(4, mean = 3.8, sd = 0.65)
)


# Kernel bandwidth
h2 <- 0.65

# Grid on which the kernels are evaluated
grid2 <- seq(
  from = min(x2) - 3 * h2,
  to   = max(x2) + 3 * h2,
  length.out = 800
)

kernel_matrix <- sapply(
  x2,
  function(xi) {
    dnorm(
      x = (grid2 - xi) / h2
    ) / h2
  }
)

kde2 <- rowMeans(kernel_matrix)

cols <- hcl.colors(
  n = length(x2),
  palette = "Dark 3"
)
pdf(
  "figures/slide2_kernels_average.pdf",
  width = 7.2,
  height = 4.5
)

par(mar = c(5, 5, 4, 6) + 0.1, xpd=TRUE)

matplot(
  grid2,
  kernel_matrix,
  type = "l",
  lty = 1,
  lwd = 2,
  col = cols,
  xlab = expression(x),
  ylab = expression(K[h](x - X[i])),
  main = " ",
  ylim = c(0, max(kernel_matrix, kde2) * 1.08)
)

lines(
  grid2,
  kde2,
  col = "black",
  lwd = 3
)


points(
  x = x2,
  y = rep(0, length(x2)),
  pch = 4,
  col = cols,
  lwd = 2,
  cex = 1.4
)

legend(
  "topright",
  inset = c(-0.25, 0),
  legend = c(
    expression(K[h](x - X[i])),
    expression(hat(f)[h](x))
  ),
  col = c("grey40", "black"),
  lty = 1,
  lwd = c(2, 4),
  bty = "n"
)

dev.off()











# Different bandwidths (just kernel)



kernel <- function(x, Xi, h){
  
  dnorm((x-Xi)/h)/h
  
}

grid <- seq(-8,8,length=1000)

Xi <- 2.5

h1 <- 0.4
h2 <- 1
h3 <- 2

pdf(
  "figures/kernel_bandwidth.pdf",
  width=7,
  height=4.5
)

plot(
  grid,
  kernel(grid,Xi,h3),
  type="l",
  lwd=3,
  col="blue",
  ylim=c(0,1.1),
  xlab="x",
  ylab=expression(K[h](x-X[i]))
)

lines(
  grid,
  kernel(grid,Xi,h2),
  lwd=3,
  col="black"
)

lines(
  grid,
  kernel(grid,Xi,h1),
  lwd=3,
  col="red"
)

abline(
  v=Xi,
  lty=2
)

legend(
  "topright",
  legend=c(
    expression(h==2),
    expression(h==1),
    expression(h==0.4)
  ),
  col=c("blue","black","red"),
  lwd=3,
  bty="n"
)

dev.off()








# KDE different bandwidths

x <- c(
  -2.3,
  -1.4,
  2.8,
  3.4,
  4.0,
  4.5
)

bandwidths <- c(
  0.10,
  0.35,
  0.70,
  2.2
)

grid <- seq(-5,7,length=1000)

densities <- lapply(
  bandwidths,
  function(h)
    density(
      x,
      bw=h,
      from=min(grid),
      to=max(grid),
      n=1000
    )
)

pdf(
  "figures/kde_bandwidth_panels.pdf",
  width=9,
  height=7
)

par(
  mfrow=c(2,2),
  mar=c(4,4,2,1)
)

titles <- ' '
for(i in 1:4){
  
  plot(
    densities[[i]],
    type="l",
    lwd=3,
    # ylim=ylim,
    main=titles,
    xlab="x",
    ylab=expression(K[h](x-X[i]))
  )
  
  points(
    x,
    lwd=2
  )
  
  mtext(
    bquote(h==.(bandwidths[i])),
    side=3,
    line=0.2,
    cex=0.9
  )
  
}

dev.off()








# Choice of kernels


u <- seq(-2, 2, length.out = 1000)
rectangular_kernel <- function(u) {
  ifelse(abs(u) <= 1, 0.5, 0)
}

triangular_kernel <- function(u) {
  ifelse(abs(u) <= 1, 1 - abs(u), 0)
}

epanechnikov_kernel <- function(u) {
  ifelse(abs(u) <= 1, 0.75 * (1 - u^2), 0)
}

gaussian_kernel <- function(u) {
  dnorm(u)
}

k_rect <- rectangular_kernel(u)
k_tri  <- triangular_kernel(u)
k_epan <- epanechnikov_kernel(u)
k_gaus <- gaussian_kernel(u)


pdf("example_kernels.pdf")


par(
  mfrow = c(2, 2),
  mar = c(4.5, 4.5, 3, 1),
  oma = c(0, 0, 3, 0)
)

line_col <- "#ff5064"

# 1. Rectangular
plot(
  u, k_rect,
  type = "l",
  col = line_col,
  lwd = 1.5,
  xlab = "u",
  ylab = "K(u)",
  main = "Rectangular",
  xlim = c(-2, 2),
  ylim = c(0, 0.52)
)

# 2. Triangular
plot(
  u, k_tri,
  type = "l",
  col = line_col,
  lwd = 1.5,
  xlab = "u",
  ylab = "K(u)",
  main = "Triangular",
  xlim = c(-2, 2),
  ylim = c(0, 1.02)
)

# 3. Epanechnikov
plot(
  u, k_epan,
  type = "l",
  col = line_col,
  lwd = 1.5,
  xlab = "u",
  ylab = "K(u)",
  main = "Epanechnikov (parabolic)",
  xlim = c(-2, 2),
  ylim = c(0, 0.78)
)

# 4. Gaussian
plot(
  u, k_gaus,
  type = "l",
  col = line_col,
  lwd = 1.5,
  xlab = "u",
  ylab = "K(u)",
  main = "Gaussian",
  xlim = c(-2, 2),
  ylim = c(0, 0.41)
)


dev.off()