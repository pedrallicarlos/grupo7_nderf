**Um Vislumbre do Outro Lado: Quantizando as Percepções do Limiar entre a Vida e a Morte**  
   
 Projeto de análise estatística descritiva e painel interativo em **R Shiny** desenvolvido sobre relatos de Experiências de Quase-Morte (EQMs) do repositório **NDERF**.  
   
 **Integrantes do Grupo**  
- Augusto França  
- Carlos Eduardo Pedralli  
- Rafael Almeida Périssé  
 **Links do Projeto**  
- **Aplicativo Shiny Hospedado:** [Acessar "Um Vislumbre do Outro Lado" no shinyapps.io](https://pedralli.shinyapps.io/um-vislumbre-do-outro-lado/ "https://pedralli.shinyapps.io/um-vislumbre-do-outro-lado/")  
- **Vídeo de Apresentação no YouTube:** [Assistir à apresentação no YouTube  
 **Banco de Dados Utilizado**](https://youtu.be/6jYLTOLBJkw "https://youtu.be/6jYLTOLBJkw")  
- **Nome:** [NDERF — Near-Death Experience Research Foundation Database](https://github.com/rfordatascience/tidytuesday/blob/main/data/2026/2026-07-21/readme.md "https://github.com/rfordatascience/tidytuesday/blob/main/data/2026/2026-07-21/readme.md") (`nde_experiences.csv`).  
- **Descrição:** Amostra estruturada com **589 relatos** de Experiências de Quase-Morte, contendo metadados demográficos e geográficos (gênero, país e idioma), datas de ocorrência e publicação (109 registros com latência válida), categorias e classificações editoriais, pontuação psicométrica na Escala Greyson (0 a 32 pontos, disponível em 587 registros), extensão textual em caracteres e oito marcadores fenomenológicos extraídos das narrativas (`ai_clinical`, `ai_obe`, `ai_unity`, `ai_esp`, `ai_hellish`, `ai_world_future`, `ai_past_lives` e `ai_aliens`).  
 **Principais Achados da Análise Descritiva**  
- **Quebra de regime na Escala Greyson:** apenas 9,0% da base agregada atinge o corte psicométrico (≥ 7 pontos), mas a taxa salta de 2,2% no regime antigo (`entry_id ≤ 1200`) para 89,1% no regime moderno (`entry_id > 1200`), refletindo uma mudança histórica no preenchimento do questionário.  
- **Curadoria editorial vs. psicometria:** a classificação editorial como EQM acompanha principalmente o risco fisiológico (*Morte Clínica*), enquanto a pontuação na Escala Greyson responde à profundidade subjetiva (*Sensação de Unidade*), efeito que persiste mesmo ao comparar textos de extensão semelhante.  
- **Evolução histórica e arco emocional:** relatos com *Vivência Aflitiva* quadruplicaram desde antes de 1980 (de 3,0% para 12,7%), e o subgrupo híbrido (*Aflitiva + Unidade*) concentra as narrativas mais extensas e de maior escore médio da amostra.  
- **Coocorrência e estabilidade temporal:** os fenômenos organizam-se em eixos consistentes (*Fora do Corpo + Percepção Extrassensorial* e *Unidade + Visões do Futuro*), e a densidade fenomenológica permanece estável mesmo após décadas de espera até o registro.  
 **Estrutura do Repositório**  
 **Aplicativo Interativo (Arquitetura Modular em Shiny)**  
- `app.R` — Interface global (`bslib`), estilos e conexão dos módulos no servidor.  
- `dados_preparacao.R` — Limpeza, padronização territorial/linguística, tradução de rótulos, paleta de alto contraste e funções auxiliares.  
- `aba01_visao_geral.R` — Aba 1: Visão Geral do Acervo.  
- `aba02_validacao.R` — Aba 2: Validação e Consistência das Classificações.  
- `aba03_correlacoes.R` — Aba 3: Associações e Correlações (Latência e Extensão vs. Greyson).  
- `aba04_intensidade.R` — Aba 4: Impacto dos Fenômenos e Extensão por Categoria.  
- `aba05_genero.R` — Aba 5: Perfil e Particularidades por Gênero.  
- `aba06_coocorrencia.R` — Aba 6: Coocorrência entre Fenômenos.  
- `aba07_fenomenos.R` — Aba 7: Análise Cruzada dos Fenômenos.  
- `aba08_geografia.R` — Aba 8: Distribuição Geográfica e Países.  
- `aba09_linha_tempo.R` — Aba 9: Linha do Tempo e Evolução Histórica.  
- `aba10_clinico_base.R` — Aba 10: Condição Clínica, Idioma e Consulta à Base.  
 **Relatório e Dados**  
- `nde_experiences.csv` — Base de dados utilizada pelo painel e pelo relatório.  
- `relatorio_vislumbre_eqm.Rmd` — Relatório analítico descritivo reprodutível em R Markdown (`bookdown`).  
- `referencias.bib` — Referências bibliográficas utilizadas no relatório.  
- `relatorio_vislumbre_final.pdf` — Versão compilada em PDF do relatório descritivo.  
 **Como Executar Localmente**  
1. Clone este repositório e abra a pasta do projeto no RStudio.  
2. Instale os pacotes necessários no console do R:  
```  
install.packages(c(    
    "shiny", "bslib", "dplyr", "tidyr", "stringr", "readr",    
    "lubridate", "plotly", "scales", "DT", "ggplot2", "knitr", "bookdown"    
  ))    
      
   
```  
1. Para abrir o painel interativo:  
```  
shiny::runApp("app.R")    
      
   
```  
1. Para compilar o relatório dinâmico:  
```  
rmarkdown::render("relatorio_vislumbre_eqm.Rmd")    
      
   
```  
**Declaração de Utilização de Inteligência Artificial**  
   
 Em conformidade com as diretrizes da disciplina, declara-se que ferramentas dse Inteligência Artificial generativa (Google Gemini) foram utilizadas como apoio técnico nas seguintes atividades:  
- Estruturação modular do aplicativo em R Shiny (`moduleServer`), refatoração visual de gráficos interativos (`plotly`) e ajustes de paleta e tradução;  
- Apoio na organização textual, revisão gramatical.  
   
 Toda a definição das perguntas analíticas, a execução e conferência dos cálculos estatísticos sobre a base `nde_experiences.csv` e a validação das interpretações foram realizadas integralmente pelos integrantes do grupo.  
