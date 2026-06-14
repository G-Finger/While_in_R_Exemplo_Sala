# Utilizando somente o laço while 

t<-0

erro <- 1e-4

passo <- 0.000001

f_t <- 1.1^t - 2

valor_real = 0

while(abs(f_t - valor_real)>erro){
  #print(paste("t:", t, "ft", f_t))
  t <- t + passo
  f_t <- 1.1^t - 2
}

print(sprintf("O valor de t é: %.4f", t))
