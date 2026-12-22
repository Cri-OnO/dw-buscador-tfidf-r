# Ejecutar desde la raíz del proyecto. Al finalizar se puede llamar a buscar().
library(dplyr)
library(tidytext)
library(ggplot2)

leer <- function(nombre) read.csv(file.path("datos", nombre), fileEncoding = "UTF-8")
guardar <- function(tabla, nombre) {
  write.csv(tabla, file.path("resultados", nombre), row.names = FALSE, fileEncoding = "UTF-8")
}
dir.create("resultados", showWarnings = FALSE)
dir.create("graficos", showWarnings = FALSE)
corpus <- inner_join(leer("catalogo.csv"), leer("resumenes.csv"), by = "doc_id")
consultas <- leer("consultas.csv")
juicios <- leer("juicios.csv")
stopifnot(nrow(corpus) >= 20, !anyDuplicated(corpus$doc_id), nrow(consultas) == 3,
          !anyDuplicated(juicios[c("consulta","doc_id")]), all(juicios$grado %in% 0:3),
          setequal(juicios$doc_id, corpus$doc_id), setequal(juicios$consulta, consultas$consulta),
          nrow(juicios) == nrow(corpus)*nrow(consultas))

# UDPipe recibe la ortografía española antes de simplificar los acentos para búsqueda.
ruta <- Sys.getenv("MODELO_UDPIPE", "cache/spanish-ancora-ud-2.5-191206.udpipe")
if (!file.exists(ruta)) {
  dir.create(dirname(ruta), recursive = TRUE, showWarnings = FALSE)
  descarga <- udpipe::udpipe_download_model("spanish-ancora", model_dir = dirname(ruta))
  ruta <- descarga$file_model
}
modelo <- udpipe::udpipe_load_model(ruta)
normalizar <- function(x) {
  x <- stringi::stri_trans_tolower(stringi::stri_trans_nfc(x), locale = "es")
  chartr("áéíóúü", "aeiouu", x) # La ñ conserva su identidad.
}
vacias <- normalizar(stopwords::stopwords("es", source = "snowball"))
lematizar <- function(textos, ids) {
  limpio <- stringi::stri_replace_all_regex(textos, "[^\\p{L}\\p{M}\\s]", " ")
  validos <- nzchar(trimws(limpio))
  if (!any(validos)) return(tibble(doc_id=character(), forma=character(), termino=character()))
  anotado <- as.data.frame(udpipe::udpipe_annotate(modelo, x=limpio[validos],
                    doc_id=ids[validos], parser="none"))
  anotado |> filter(upos %in% c("NOUN","VERB","ADJ","ADV","PROPN"), !is.na(lemma)) |>
    transmute(doc_id, forma=token, termino=normalizar(lemma)) |>
    filter(grepl("^[a-zñ]+$", termino), !termino %in% vacias, !normalizar(forma) %in% vacias)
}
tokens <- lematizar(corpus$resumen, corpus$doc_id)
stopifnot(setequal(tokens$doc_id, corpus$doc_id))
indice <- tokens |> count(doc_id, termino, name="n") |>
  tidytext::bind_tf_idf(termino, doc_id, n) |> arrange(termino, doc_id)
vocab <- indice |> group_by(termino) |> summarise(df=n(), idf=first(idf), .groups="drop")
normas <- indice |> group_by(doc_id) |> summarise(norma=sqrt(sum(tf_idf^2)), .groups="drop")
# Los postings evitan recorrer todos los términos al buscar. Cada documento mantiene
# su norma completa aunque solo algunos términos estén presentes en la consulta.
postings <- split(indice, indice$termino)
guardar(indice,"indice_invertido.csv")
guardar(vocab,"vocabulario.csv")
guardar(tokens |> count(forma, termino, name="apariciones"), "formas_y_lemas.csv")

vector_consulta <- function(texto, ponderacion) {
  lematizar(texto, "consulta") |> distinct(termino) |> inner_join(vocab, by="termino") |>
    mutate(peso = if (ponderacion == "IDF") idf else 1)
}
puntuar <- function(q) {
  norma_q <- sqrt(sum(q$peso^2))
  productos <- tibble(doc_id=character(), producto=double())
  if (norma_q > 0) {
    productos <- bind_rows(postings[q$termino]) |> inner_join(select(q, termino, peso), by="termino") |>
      group_by(doc_id) |> summarise(producto=sum(tf_idf*peso), .groups="drop")
  }
  normas |> left_join(productos, by="doc_id") |>
    mutate(coseno=if_else(norma > 0 & norma_q > 0, coalesce(producto,0)/(norma*norma_q),0)) |>
    left_join(select(corpus, doc_id, etiqueta), by="doc_id") |>
    select(doc_id, etiqueta, coseno) |> arrange(desc(coseno), doc_id)
}
buscar <- function(texto, k=3L, ponderacion=c("IDF","Binaria")) {
  stopifnot(is.character(texto), length(texto)==1, !is.na(texto),
            length(k)==1, is.finite(k), k>=0, k==floor(k))
  q <- vector_consulta(texto, match.arg(ponderacion))
  puntuar(q) |> filter(coseno > 0) |> head(k)
}
dcg <- function(grados,k=3L) {
  rel <- head(grados,k)
  sum((2^rel-1)/log2(seq_along(rel)+1))
}
rankings <- list(); metricas <- list(); vectores <- list()
for (i in seq_len(nrow(consultas))) {
  id <- consultas$consulta[i]
  verdad <- filter(juicios, consulta==id)
  ideal <- dcg(sort(verdad$grado,decreasing=TRUE))
  for (tipo in c("Binaria","IDF")) {
    q <- vector_consulta(consultas$texto[i], tipo)
    nombre <- paste(id,tipo)
    vectores[[nombre]] <- mutate(q, consulta=id, modelo=tipo)
    ranking <- puntuar(q) |> left_join(select(verdad, doc_id, grado), by="doc_id") |>
      mutate(puesto=row_number(), consulta=id, modelo=tipo)
    rankings[[nombre]] <- ranking
    ganancia <- dcg(ranking$grado[ranking$coseno > 0])
    metricas[[nombre]] <- tibble(consulta=id, modelo=tipo, dcg=ganancia, idcg=ideal,
                                ndcg=if (ideal>0) ganancia/ideal else 0)
  }
}
ranking <- bind_rows(rankings); evaluacion <- bind_rows(metricas)
guardar(ranking,"rankings.csv"); guardar(evaluacion,"ndcg.csv")
guardar(bind_rows(vectores),"vectores_consulta.csv")
stopifnot(all(ranking$coseno >= 0 & ranking$coseno <= 1+1e-10),
          all(evaluacion$ndcg>=0 & evaluacion$ndcg<=1+1e-10),
          nrow(buscar("123 !!!"))==0, nrow(buscar("zzzxxyy"))==0)
tema <- theme_minimal(base_size=12) + theme(panel.grid.minor=element_blank(),
                  plot.title=element_text(face="bold"), legend.position="bottom")
comparacion <- ggplot(evaluacion, aes(consulta, ndcg, fill=modelo)) +
  geom_col(position=position_dodge(.76), width=.68) +
  geom_text(aes(label=sprintf("%.3f",ndcg)),position=position_dodge(.76),vjust=-.35,size=3.6) +
  scale_y_continuous(limits=c(0,1.12),breaks=seq(0,1,.25)) +
  scale_fill_manual(values=c(Binaria="#7E929A",IDF="#145F70")) + tema +
  labs(x="Consulta de prueba",y="nDCG@3",fill="Consulta",title="Calidad de los tres primeros resultados")
ggsave("graficos/evaluacion.png", comparacion,width=7.1,height=3.4,dpi=180,bg="white")
top <- filter(ranking, modelo=="IDF",puesto<=3, coseno>0)
grafico <- ggplot(top,aes(coseno,reorder(paste(consulta,doc_id,sep=" · "),coseno))) +
  geom_col(fill="#145F70",width=.65) + facet_wrap(~consulta,scales="free_y",ncol=1) +
  geom_text(aes(label=sprintf("%.3f",coseno)),hjust=-.12,size=3.2) +
  scale_x_continuous(expand=expansion(mult=c(0,.19))) + tema +
  labs(x="Similitud coseno", y=NULL,title="Documentos recuperados por la consulta ponderada")
ggsave("graficos/top_tres.png",grafico,width=7.1,height=4.9,dpi=180,bg="white")
writeLines(c(paste("Ejecución desde RStudio:", Sys.getenv("RSTUDIO")=="1"),
             paste("Modelo lingüístico:", basename(ruta)),capture.output(sessionInfo())),
           "resultados/entorno.txt")
print(evaluacion)
print(select(top,consulta,puesto,doc_id,etiqueta,coseno,grado),n=9)
