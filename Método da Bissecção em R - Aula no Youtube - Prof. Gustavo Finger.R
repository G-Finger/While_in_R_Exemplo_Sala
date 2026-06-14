

# Elaboração de um gráfico para melhor visualização. 

plotar_funcao <- function(f, xmin, xmax, pontos = 100) {
  
  # Gera 'pontos' valores igualmente espaçados no intervalo
  x <- seq(xmin, xmax, length.out = pontos)
  
  # Calcula os valores da função
  y <- sapply(x, f) # sapply já está dentro do R
  
  # Cria o gráfico
  plot(x, y,
       type = "l",
       lwd = 2,
       xlab = "t",
       ylab = "f(t)",
       main = expression(f(t) == 1.1^t - 2))
  
  # Adiciona os eixos
  abline(h = 0, col = "red", lwd = 2, lty = 4)
  abline(v = 0, col = "red", lwd = 2, lty = 4)
  
  # Adiciona grade
  axis(1, at = seq(xmin, xmax, by = 1))
  points(0, 0, pch = 19, col = "red", cex = 1.0)
  text(0, 0, "(0,0)", pos = 3)
  grid()
}


# Criando a função
f <- function(t) {
  1.1^t - 2
                 }

plotar_funcao(f, -5, 10)

# verificar o intervalo que o cruza o eixo x

verificar_intervalos_funcao <- function(f, xmin, xmax, passo) {
  
  intervalos <- list()  # lista para guardar os intervalos
  
  x_atual <- xmin
  f_atual <- f(x_atual)
  
  while (x_atual < xmax) {
    
    x_prox <- x_atual + passo
    f_prox <- f(x_prox)
    
    # Verificando se há troca de sinal ou se um valor é zero
    if (f_atual == 0) {
      
      intervalos[[length(intervalos) + 1]] <- c(x_atual, x_atual)
      
    } else if (f_atual * f_prox < 0) {
      
      intervalos[[length(intervalos) + 1]] <- c(x_atual, x_prox)
      
    }
    
    x_atual <- x_prox
    f_atual <- f_prox
  }
  
  return(intervalos)
}

verificar_intervalos_funcao(f, -5, 10, 1)

# Método da Bissecção. 

bisseccao <- function(f, a, b, prec = 1e-6, max_iter = 100) {
  
    fa <- f(a)
    fb <- f(b)
    
    if (fa * fb > 0) {
      stop("O intervalo não contém troca de sinal.")
    }
  
      dados <- data.frame(
        Iteracao = numeric(),
        a = numeric(),
        b = numeric(),
        m = numeric(),
        fm = numeric()
      )
  
    for (iter in 0:max_iter) {
    
          m <- (a + b) / 2
          fm <- f(m)
    
            dados <- rbind(dados,
                           data.frame(
                          Iteracao = iter,
                          a = a,
                          b = b,
                          m = m,
                          fm = fm
                                    )
                          )
    
    if (abs(fm) < prec || (b - a)/2 < prec) {
      return(list(
        raiz = m,
        df = dados,
        iteracoes = iter
                 ))
                                            }
    
    if (fa * fm < 0) {
            b <- m
            fb <- fm
                     } else {
            a <- m
            fa <- fm
                            }
                    }
  
  return(list(
    raiz = (a + b)/2,
    df = dados,
    iteracoes = max_iter
  ))
}




