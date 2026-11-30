#############################################################################################################.
### CCI_functions_Nov26S.R  (work in progress, 30 November 2026)
### The Conceptual Complexity Index (CCI) of McMahon and Naylor, "Getting Through", with the November 2026 dictionary
###   (Nov26S: 5,236 stemmed terms in ten topics, 959 of them "basic", i.e. listed by an introductory textbook's glossary
###   or index) and the index's four features:
###     Feature 1  the proportion of jargon (PoJ);
###     Feature 2  the degree of specialisation: basic terms count w_basic = 0.5 times (PoJ_w);
###     Feature 3  the breadth of distinct terms within a topic, alpha = 2 (PoJstar);
###     Feature 4  the number of topics the jargon spans, v = 90, T_bar = 10 topics (Phi_d).
###   CCI = 100 x sum over topics of the breadth-adjusted jargon words x Phi_d / words in the text.
### The code is the function used for every score in the new version of the paper now in preparation (not yet public). Steps: (1) tokenise; (2) guards: listed common
###   words that share a stem with a single-word term are kept apart from it; (3) stem, compound the phrases, keep the
###   dictionary terms; (4) basic-tier term counts times w_basic; (5) Features 1-4 and the CCI.
### Usage:
###   source("CCI_functions_Nov26S.R")
###   d <- load_Nov26S("jargon_dictionary_Nov26S.Rda")
###   cci_Nov26S(c("text one ...", "text two ..."), dict = d)
### Output, one row per text: doc_id, Wi (words), Wj_raw (jargon words), PoJ (Feature 1, %), PoJ_w (Feature 2, %, weighted),
###   PoJstar (Feature 3, %, within-topic breadth on the weighted counts), n_topics, Phi_d (Feature 4), CCI (0-100 scale),
###   jargon (the dictionary terms found, as stems, in order).
### Requires: quanteda, dplyr, tidyr, stringr. Tested with quanteda 4.x. The stemmer is quanteda's default (English).
#############################################################################################################.
suppressPackageStartupMessages({ library(quanteda); library(dplyr); library(tidyr); library(stringr) })

load_Nov26S <- function(dict_file = "jargon_dictionary_Nov26S.Rda") {
  e <- new.env(); load(dict_file, envir = e)
  stopifnot(length(e$dictionary_topic_map) == length(e$dictionary_tier))
  list(map = e$dictionary_topic_map, guards = e$dictionary_guards,
       basic = names(e$dictionary_tier)[e$dictionary_tier == "basic (introductory glossary/index)"])
}

## (1) tokenise, without the final stemming (the lines between the braces are cci/CCI_functions_Nov26v5.R lines 72-80)
gm_tokenise_stage1 <- function(text){
  text = text %>% str_replace_all(regex("\\bimportan(t|tly|ce)\\b", ignore_case = TRUE), "importan") %>% str_replace_all(regex("\\bderiv(e|es|ed|ing|ation|ations)\\b", ignore_case = TRUE), "derivx")  # [Nov26v3 guards, revision_2026 8 Nov 2026] 'important' and 'derive' are not the jargon stems 'import' and 'deriv'
  text = text %>% str_replace_all("\\bAgents?\\b", "Boeagentx") %>% str_replace_all(regex("\\bestate agents?\\b", ignore_case = TRUE), "estate estateagentx") %>% str_replace_all(regex("\\bstructur(e|es|ed|ing)\\b", ignore_case = TRUE), "structurx") %>% str_replace_all(regex("\\boptimism\\b", ignore_case = TRUE), "optimismx") %>% str_replace_all(regex("\\bmultipl(y|ied|ies|ying)\\b", ignore_case = TRUE), "multiplyx") %>% str_replace_all(regex("\\bintermediates?\\b", ignore_case = TRUE), "intermediatex") %>% str_replace_all(regex("\\bmechanic(s|al|ally)?\\b", ignore_case = TRUE), "mechanicx") %>% str_replace_all(regex("\\brigid(ly)?\\b", ignore_case = TRUE), "rigidx") %>% str_replace_all(regex("\\bsegment(s|ed)?\\b", ignore_case = TRUE), "segmentx") %>% str_replace_all(regex("\\bdispers(e|ed|es)\\b", ignore_case = TRUE), "dispersex") %>% str_replace_all(regex("\\bempires?\\b", ignore_case = TRUE), "empirex") %>% str_replace_all(regex("\\bvolatile\\b", ignore_case = TRUE), "volatilex") %>% str_replace_all(regex("\\bmain refinancing\\b", ignore_case = TRUE), "mainrefinancingx")  # [Nov26v5 guards, revision_2026 9 Nov 2026, script 179] words that share a stem with a Nov26v5 term but are not it (BoE Agents, estate agents, structure, optimism, multiply, intermediate, mechanical, rigid, segment, disperse, empire, volatile)
  # Get rid of punctuation for consistency with the dictionary structure
  text = text %>%
    str_replace_all("(('|’) )", " ") %>%
    str_replace_all("(-)", " ") %>%
    str_replace_all("(('|’)s)", "") %>%
    str_replace_all("(('|’)re)", "re") %>%
    str_replace_all("(('|’)ve)", "ve")
  as.character(lapply(text, tolower)) %>% tokens(remove_numbers = TRUE, remove_punct = TRUE)
}
gm_stem <- function(tk) tokens_wordstem(tk, language = quanteda_options("language_stemmer"))

cci_Nov26S <- function(text, doc_id = paste0("text", seq_along(text)), dict = load_Nov26S(), w_basic = 0.5,
                        alpha = 2, v = 90, T_bar = 10) {
  text <- unname(as.character(text)); stopifnot(length(doc_id) == length(text), !anyDuplicated(doc_id))
  map <- dict$map; guards <- dict$guards; stems <- names(map)
  Wi <- as.numeric(ntoken(tokens(text), remove_punct = TRUE))
  tk0 <- gm_tokenise_stage1(text); docnames(tk0) <- doc_id
  ## (2) guards
  phr <- stems[grepl("_", stems)]; vmap <- setNames(stems, stems)
  if (!is.null(guards) && nrow(guards)) {
    gw <- unique(guards$word); tk <- tokens_replace(tk0, gw, paste0("zgrd", gw), valuetype = "fixed")
    gs <- setNames(vapply(paste0("zgrd", gw), function(w) as.character(gm_stem(tokens(w)))[1], ""), gw)
    gstem <- split(unname(gs[guards$word]), guards$stem)
    var <- unlist(lapply(phr, function(p) { s <- strsplit(p, "_")[[1]]; alt <- lapply(s, function(x) unique(c(x, gstem[[x]])))
      if (all(lengths(alt) == 1)) return(NULL); g <- expand.grid(alt, stringsAsFactors = FALSE); vv <- apply(g, 1, paste, collapse = "_"); setNames(rep(p, length(vv)), vv)[vv != p] }))
    if (length(var)) vmap <- c(vmap, var)
  } else tk <- tk0
  ## (3) stem, compound, select
  tks <- gm_stem(tk)
  allp <- names(vmap)[grepl("_", names(vmap))]
  tkc <- tokens_compound(tks, pattern = phrase(gsub("_", " ", allp)))
  sel <- tokens_select(tkc, names(vmap), selection = "keep", valuetype = "fixed", case_insensitive = TRUE, window = 0)
  jg <- vapply(as.list(sel), function(z) paste(unname(vmap[z]), collapse = " "), "")
  ## (4) term counts, basic tier weighted
  lst <- str_split(jg, " ")
  tt <- tibble(doc = rep(doc_id, lengths(lst)), term = unlist(lst)) %>% filter(term != "") %>% count(doc, term, name = "n") %>%
    mutate(len = str_count(term, "_") + 1L, topic = unname(map[term])) %>% filter(!is.na(topic)) %>% mutate(basic = term %in% dict$basic)
  raw <- tt %>% group_by(doc) %>% summarise(Wj_raw = sum(n * len), .groups = "drop")
  tw <- tt %>% mutate(n = ifelse(basic, w_basic * n, n)) %>% filter(n > 0)
  ## (5) features and the CCI
  bt <- tw %>% group_by(doc, topic) %>% summarise(Wjt = sum(n * len), S = sum(n), Q = sum(n^2), .groups = "drop") %>%
    mutate(psi = sqrt(Q) / S, Psi = psi^log10(alpha), Wjt_star = Wjt / Psi)
  bd <- bt %>% group_by(doc) %>% summarise(Wj = sum(Wjt), n_topics = sum(Wjt_star > 0), sum_Wjt_star = sum(Wjt_star), .groups = "drop")
  tibble(doc_id = doc_id, Wi = Wi) %>% left_join(raw, by = c("doc_id" = "doc")) %>% left_join(bd, by = c("doc_id" = "doc")) %>%
    mutate(across(c(Wj_raw, Wj, n_topics, sum_Wjt_star), ~ replace_na(.x, 0)),
           Phi_d = ifelse(n_topics > 0, log10(T_bar + v) / (log10(T_bar + v) - log10(n_topics)), 0),
           PoJ = 100 * Wj_raw / Wi, PoJ_w = 100 * Wj / Wi, PoJstar = 100 * sum_Wjt_star / Wi,
           CCI = 100 * sum_Wjt_star * Phi_d / Wi, jargon = jg) %>%
    select(doc_id, Wi, Wj_raw, PoJ, PoJ_w, PoJstar, n_topics, Phi_d, CCI, jargon)
}
