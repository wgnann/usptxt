library(dplyr)
library(tidyr)
library(ggplot2)

# tratamento de linha de comando
args <- commandArgs(trailingOnly=TRUE)
if (length(args) == 0) {
    print("uso: Rscript usp_sal.R [USP.txt] [unidade] [base|split] [mediana|media]")
    q()
}
url <- args[1]
unidade = ""
if (length(args) >= 2)
    unidade <- args[2]
modo = ""
if (length(args) >= 3)
    modo <- args[3]

U <- read.csv2(url)
colnames(U)[colnames(U) == 'Unid.Orgão'] <- 'unid'
colnames(U)[colnames(U) == 'Categoria'] <- 'cat'
colnames(U)[colnames(U) == 'Classe'] <- 'classe'
colnames(U)[colnames(U) == 'Ref.MS'] <- 'sub'
colnames(U)[colnames(U) == 'Salário.Mensal'] <- 'sal'

if (unidade != "") {
    temp <- U %>% filter(unid == unidade)
} else {
    temp <- U
}

grupos = c("base")
if (modo == "split") {
    grupos = c("base", "nivel", "sub")
}

## funcionário celetista ou autárquico
cfunc <- c('Celetista', 'Func Aut')
func <- temp %>%
    filter(cat %in% cfunc) %>%
    separate(classe, into = c('base', 'nivel'), sep = ' ') %>%
    group_by(across(all_of(grupos))) %>%
    summarise(media = mean(sal), mediana = median(sal), cont = n())

campos = c(grupos, c("media", "mediana", "cont"))
df <- data.frame(func[campos])
write.csv(df,'sal.csv')
print(df)
