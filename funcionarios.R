library(dplyr)
library(ggplot2)

#hash <- "2LXLxJnetJJwE2k"
#base <- "https://arquivos.ime.usp.br/public.php/dav/files/"
#file <- "USP1.txt"
#url <- paste(base, hash, "/", file, sep="")
# override
args <- commandArgs(trailingOnly=TRUE)
url <- args[1]
U <- read.csv2(url)
colnames(U)[colnames(U) == 'Unid.Orgão'] <- 'unid'
colnames(U)[colnames(U) == 'Depto.Setor'] <- 'setor'
colnames(U)[colnames(U) == 'Categoria'] <- 'cat'
colnames(U)[colnames(U) == 'Função'] <- 'func'

# filtros
## docente
doc <- U %>%
    count(unid, cat) %>%
    filter(cat == 'Docente') %>%
    group_by(unid) %>%
    summarise(doc = sum(n))

## funcionário celetista ou autárquico
cfunc <- c('Celetista', 'Func Aut')
func <- U %>%
    count(unid, cat) %>%
    filter(cat %in% cfunc) %>%
    group_by(unid) %>%
    summarise(func = sum(n))

## funcionário de TI por função
cti <- c(
    'Analista de Sistemas',
    'Técnico em Informática',
    'Técnico de Rede de Computador',
    'Técnico de Telecomunicações'
)
ti <- U %>%
    filter(cat %in% cfunc) %>%
    count(unid, func) %>%
    filter(func %in% cti) %>%
    group_by(unid) %>%
    summarise(ti = sum(n))

## funcionário de STI / DTI com função distinta
cnti <- c(
    'Seção Técnica de Informática',
    'Divisão Técnica de Informática',
    'Centro de Tecnologia da Informação - "Luiz de Queiroz"',
    'Centro de Tecnologia da Informação - Ribeirão Preto',
    'Centro de Tecnologia da Informação - São Carlos',
    'Centro de Tecnologia da Informação - São Paulo',
    'Divisão de Apoio Tecnológico',
    'Divisão de Informática',
    'Divisão de Serviços de Ti',
    'Divisão de Sistemas',
    'Serviço de Informática',
    'Serviço de Tecnologia da Informação',
    'Serviço de Tecnologia da Informação e Comunicação',
    'Seção de Administração de Banco de Dados',
    'Seção de Apoio ao Desenvolvimento da Tecnologia da Informação',
    'Seção de Conectividade',
    'Seção de Desenvolvimento de Software',
    'Seção de Internuvem',
    'Seção de Informática',
    'Seção de Redes',
    'Seção de Serviços de Ti de "Luiz de Queiroz"',
    'Seção de Serviços de Ti de Ribeirão Preto',
    'Seção de Serviços de Ti de São Carlos',
    'Seção de Sistemas ""Luiz de Queiroz',
    'Seção de Sistemas de Ribeirão Preto',
    'Seção de Sistemas de São Carlos',
    'Seção de Tecnologia da Informação',
    'St de Suporte e Produção',
    'Setor de Conectividade',
    'Setor de Configuração',
    'Setor de Hardware',
    'Setor de Redes',
    'Setor de Software',
    'Setor de Suporte ao Usuário',
    'Gestão de Sistemas de Apoio Tecnológico',
    'Gestão de Tecnologia e Informação'
)
nti <- U %>%
    filter(cat %in% cfunc) %>%
    filter(! func %in% cti) %>%
    count(unid, setor) %>%
    filter(setor %in% cnti) %>%
    group_by(unid) %>%
    summarise(nti = sum(n))

# join
temp <- full_join(doc, func, by = 'unid') %>% replace(is.na(.), 0)
temp2 <- full_join(temp, ti, by = 'unid') %>% replace(is.na(.), 0)
total <- full_join(temp2, nti, by = 'unid') %>% 
    replace(is.na(.), 0) %>%
    filter(ti+nti != 0)

# adiciona proporções
t <- data.frame(total)

# (doc + func) / ti
prop_ti <- (t$doc + t$func) / (t$ti + t$nti)
final_ti <- data.frame(t, prop_ti) %>% arrange(prop_ti)

# func / doc
prop <- t$func/(t$doc)
final_fd <- data.frame(t, prop) %>% arrange(prop) %>% filter(doc > 0) %>% filter(prop < 2)

# plot
exatas <- c('IQ', 'IME', 'IFSC', 'IO', 'IF', 'IGc', 'EP', 'ICMC', 'IAG')
unidade <- c('outros', 'exatas', 'IME')[(final_ti$unid %in% exatas) + (final_ti$unid == 'IME') + 1]
plot <- ggplot(final_ti, aes(x=reorder(unid,-prop_ti), y=prop_ti, fill=unidade)) + geom_col() + labs(x=NULL, y='(doc + func) / TI') + coord_flip() + scale_x_discrete(guide = guide_axis(n.dodge = 2)) + theme(axis.text = element_text(size=10))
ggsave('prop_ti.pdf', dpi = 100, unit = 'px')

unidade <- c('outros', 'exatas', 'IME')[(final_fd$unid %in% exatas) + (final_fd$unid == 'IME') + 1]
plot <- ggplot(final_fd, aes(x=reorder(unid,-prop), y=prop, fill=unidade)) + geom_col() + labs(x=NULL, y='proporção funcionário por docente') + coord_flip() + scale_x_discrete(guide = guide_axis(n.dodge = 2)) + theme(axis.text = element_text(size=10))
ggsave('prop.pdf', dpi = 100, unit = 'px')

print(final_ti)
write.csv(final_ti,'final_ti.csv')

print(final_fd)
write.csv(final_fd,'final_fd.csv')
