setwd("C:/Users/kdeck/Desktop/AI_FIXED")
print(getwd())

packages <- c("readxl", "dplyr", "tidyr", "purrr", "ggplot2", "openxlsx",
              "lme4", "broom.mixed", "emmeans", "gridExtra", "grid", "scales", "viridisLite")
missing_packages <- setdiff(packages, rownames(installed.packages()))
if (length(missing_packages)) install.packages(missing_packages, repos = "https://cloud.r-project.org")
invisible(lapply(packages, library, character.only = TRUE))
set.seed(20261022)

root <- "Results"
for (folder in c(root, file.path(root,"Tables_Excel"), file.path(root,"Tables_PNG"),
                 file.path(root,"Tables_TIFF"), file.path(root,"Figures_PNG"),
                 file.path(root,"Figures_TIFF"), file.path(root,"Diagnostics"))) {
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
}

save_table <- function(x, name, note = "", max_image_rows = 28) {
  x <- as.data.frame(x)
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "Results")
  openxlsx::writeData(wb, "Results", x, startRow = 3, withFilter = TRUE)
  openxlsx::writeData(wb, "Results", name, startRow = 1)
  openxlsx::freezePane(wb, "Results", firstActiveRow = 4)
  if (ncol(x) > 0) {
    openxlsx::addStyle(wb, "Results", openxlsx::createStyle(textDecoration = "bold", fgFill = "#E6ECF1"),
                       rows = 3, cols = seq_len(ncol(x)), gridExpand = TRUE)
    openxlsx::setColWidths(wb, "Results", cols = seq_len(ncol(x)), widths = "auto")
  }
  if (nzchar(note)) {
    openxlsx::addWorksheet(wb, "Notes")
    openxlsx::writeData(wb, "Notes", note)
    openxlsx::setColWidths(wb, "Notes", 1, 100)
  }
  openxlsx::saveWorkbook(wb, file.path(root,"Tables_Excel",paste0(name,".xlsx")), overwrite = TRUE)
  if (!nrow(x) || !ncol(x)) return(invisible(NULL))
  preview <- utils::head(x, max_image_rows)

  preview[] <- lapply(preview, function(v) {
    z <- as.character(v); z[is.na(z)] <- "NA"
    ifelse(nchar(z) > 38, paste0(substr(z,1,35),"..."),z)
  })
  tg <- gridExtra::tableGrob(preview, rows = NULL,
    theme = gridExtra::ttheme_minimal(base_size = 9,
      colhead = list(fg_params = list(fontface = "bold", col = "black"),
                     bg_params = list(fill = "#E6ECF1", col = NA)),
      core = list(bg_params = list(fill = rep(c("white", "#F6F8FA"), length.out = nrow(preview)), col = NA))))
  title <- grid::textGrob(gsub("_", " ", name), x = 0, hjust = 0,
                         gp = grid::gpar(fontsize=12, fontface="bold"))
  g <- gridExtra::arrangeGrob(title,tg,ncol=1,heights=c(0.5, nrow(preview)*0.30+0.7))
  width <- max(8, min(16, 1.45*ncol(preview)))
  height <- max(2, min(13, 0.38*nrow(preview)+1.1))
  for (ext in c("png","tiff")) {
    filename <- file.path(root, paste0("Tables_",toupper(ext)), paste0(name,".",ifelse(ext=="tiff","tiff","png")))
    if (ext=="png") grDevices::png(filename,width=width,height=height,units="in",res=300,bg="white")
    else grDevices::tiff(filename,width=width,height=height,units="in",res=600,compression="lzw",bg="white")
    grid::grid.draw(g); grDevices::dev.off()
  }
  invisible(NULL)
}

save_figure <- function(plot, name, width = 7, height = 4.8) {
  ggplot2::ggsave(file.path(root,"Figures_PNG",paste0(name,".png")),
                  plot=plot,width=width,height=height,units="in",dpi=300,bg="white")
  ggplot2::ggsave(file.path(root,"Figures_TIFF",paste0(name,".tiff")),
                  plot=plot,width=width,height=height,units="in",dpi=1200,
                  device="tiff",compression="lzw",bg="white")
}

plot_theme <- function() ggplot2::theme_classic(base_size = 11) +
  ggplot2::theme(legend.position="bottom", strip.background=element_blank(),
                 axis.text=element_text(colour="black"))
platform_levels <- c("SONAR","GPT","Gemini","Claude")

file_igispa <- "AI_IGISPA_FIXED.xlsx"
file_oi     <- "AI_OI_FIXED.xlsx"
stopifnot(file.exists(file_igispa),file.exists(file_oi))
igispa <- readxl::read_excel(file_igispa) %>% mutate(literature = "DD")
oi     <- readxl::read_excel(file_oi)     %>% mutate(literature = "CRD")
raw <- dplyr::bind_rows(igispa,oi)
required <- c("pdf_id","variable_id","variable_type","ai_platform", "human_value",
              "ai_value","evaluation","human_numeric","ai_numeric","literature")
stopifnot(all(required %in% names(raw)))

data <- raw %>%
  mutate(across(c(pdf_id, variable_id, variable_type, ai_platform, evaluation, literature),
                ~ trimws(as.character(.x))),
         evaluation = tolower(evaluation),
         ai_platform = factor(toupper(ai_platform),
                              levels=c("SONAR","GPT","GEMINI","CLAUDE"),
                              labels=platform_levels),
         literature = factor(literature,levels=c("DD","CRD")),
         variable_type = factor(variable_type,levels=c("numerical","categorical","free_text")),
         correct = as.integer(evaluation=="correct"),
         free_text_outcome = case_when(
           evaluation=="correct" ~ "Correct",
           evaluation %in% c("incorrect","wrong_context") ~ "Incorrect",
           evaluation=="hallucinated" ~ "False/fabricated",
           evaluation=="missing" ~ "Missing",
           TRUE ~ NA_character_),
         article_id = interaction(literature,pdf_id,drop=TRUE),
         item_id = interaction(literature,pdf_id,variable_id,drop=TRUE))
if (any(is.na(data$ai_platform)) || any(is.na(data$variable_type)))
  stop("Unexpected platform or variable type: inspect your input workbook.")
if (any(is.na(data$free_text_outcome)))
  stop("Unrecognised evaluation label: inspect the input workbooks.")
key_counts <- data %>% count(literature,pdf_id,variable_id,ai_platform) %>% filter(n!=1)
if (nrow(key_counts)) stop("Duplicated extraction keys found. Resolve these before statistical testing.")
qc <- data %>% group_by(literature) %>% summarise(
  articles=n_distinct(pdf_id),variables=n_distinct(variable_id),
  extraction_rows=n(), numerical=sum(variable_type=="numerical"),
  categorical=sum(variable_type=="categorical"),free_text=sum(variable_type=="free_text"),
  .groups="drop")
save_table(qc,"Table_01_Data_overview",
           "One row = one LLM-variable-article evaluation; these are not independent observations.")
save_table(data %>% count(literature,variable_type,evaluation,name="n"),"Table_02_Evaluation_counts")
shared <- intersect(unique(igispa$variable_id),unique(oi$variable_id))
save_table(data.frame(variable_id=sort(shared)),"Table_03_Shared_variables")

save_table(data %>% select(literature,pdf_id,variable_id,variable_type,
                           ai_platform,human_value,ai_value,evaluation,correct),
           "Supplement_01_Scored_data",max_image_rows=12)

B <- 1000
cluster_accuracy <- function(df, B=1000) {
  a <- df %>% group_by(article_id) %>% summarise(n=n(),hits=sum(correct),.groups="drop")
  if (nrow(a)<2) return(tibble(n=nrow(df),n_correct=sum(df$correct),
                              accuracy=mean(df$correct),low=NA_real_,high=NA_real_,articles=nrow(a)))
  vals <- replicate(B,{
    sampled <- sample(seq_len(nrow(a)),replace=TRUE,size=nrow(a))
    sum(a$hits[sampled])/sum(a$n[sampled])
  })
  tibble(n=nrow(df),n_correct=sum(df$correct),accuracy=mean(df$correct),
         low=unname(quantile(vals,.025)),high=unname(quantile(vals,.975)),
         articles=nrow(a))
}
accuracy <- data %>% group_by(literature,ai_platform,variable_type) %>%
  group_modify(~cluster_accuracy(.x,B)) %>% ungroup() %>%
  mutate(across(c(accuracy,low,high),~round(.x*100,1)))
save_table(accuracy,"Table_04_Accuracy_by_variable_type",
  "Accuracy = correct / all evaluated fields. Low/high are article-bootstrap percentile 95% confidence limits (percent).")
overall <- data %>% group_by(literature,ai_platform) %>%
  group_modify(~cluster_accuracy(.x,B)) %>% ungroup() %>%
  mutate(across(c(accuracy,low,high),~round(.x*100,1)))
save_table(overall,"Table_05_Overall_accuracy",
           "Unadjusted accuracy; datasets contain different variable mixes.")

p1 <- ggplot(overall,aes(x=ai_platform,y=accuracy,shape=literature,linetype=literature,group=literature)) +
  geom_point(position=position_dodge(width=.35),size=2.5) +
  geom_errorbar(aes(ymin=low,ymax=high),position=position_dodge(width=.35),width=.12) +
  scale_y_continuous(limits=c(0,100),breaks=seq(0,100,20)) +
  labs(x="LLM",y="Correct extractions (%)",shape="Literature type",linetype="Literature type") + plot_theme()
save_figure(p1,"Figure_01_Overall_accuracy")
p2 <- ggplot(accuracy,aes(x=ai_platform,y=accuracy,shape=literature,group=literature)) +
  geom_point(position=position_dodge(width=.35),size=2.3) +
  geom_errorbar(aes(ymin=low,ymax=high),position=position_dodge(width=.35),width=.12) +
  facet_wrap(~variable_type,nrow=1) +
  scale_y_continuous(limits=c(0,100),breaks=seq(0,100,20)) +
  labs(x="LLM",y="Correct extractions (%)",shape="Literature type") + plot_theme()
save_figure(p2,"Figure_02_Accuracy_by_type",width=8.2)

cochran_q <- function(m) {
  m <- as.matrix(m); k <- ncol(m); N <- nrow(m)
  C <- colSums(m); R <- rowSums(m); T <- sum(m)
  den <- k*T-sum(R^2)
  if (N<2 || den<=0) return(tibble(n_items=N,Q=NA_real_,df=k-1,p_value=NA_real_))
  Q <- (k-1)*(k*sum(C^2)-T^2)/den
  tibble(n_items=N,Q=Q,df=k-1,p_value=pchisq(Q,k-1,lower.tail=FALSE))
}
make_matched <- function(df) {
  df %>% select(item_id,ai_platform,correct) %>%
    pivot_wider(names_from=ai_platform,values_from=correct) %>%
    tidyr::drop_na(all_of(platform_levels))
}
q_results <- purrr::map_dfr(c("DD","CRD"),function(lit){
  x <- make_matched(filter(data,literature==lit))
  bind_cols(tibble(literature=lit),cochran_q(x[,platform_levels]))
})
save_table(q_results,"Table_06_Cochran_Q",
           "Cochran Q tests marginal equality on matched items; p-values do not additionally adjust for article clustering.")

pairs <- combn(platform_levels,2,simplify=FALSE)
mcnemar_one <- function(x,a,b) {
  tab <- table(factor(x[[a]],levels=0:1),factor(x[[b]],levels=0:1))
  discordant <- tab[1,2]+tab[2,1]
  p <- if(discordant==0) 1 else if(discordant<25) {

    stats::binom.test(tab[1,2],discordant,p=.5)$p.value
  } else stats::mcnemar.test(tab,correct=TRUE)$p.value
  tibble(model_1=a,model_2=b,n_items=nrow(x),
         model_1_only_correct=unname(tab[2,1]),model_2_only_correct=unname(tab[1,2]),
         difference_percentage_points=100*(mean(x[[a]])-mean(x[[b]])),p_value=p)
}
mcnemar_results <- purrr::map_dfr(c("DD","CRD"),function(lit){
  x <- make_matched(filter(data,literature==lit))
  res <- purrr::map_dfr(pairs,~mcnemar_one(x,.x[1],.x[2]))
  res %>% mutate(literature=lit,p_holm=p.adjust(p_value,"holm"))
})
save_table(mcnemar_results,"Table_07_Pairwise_McNemar",
           "Exact binomial p-values for <25 discordant pairs; otherwise continuity-corrected McNemar. Holm-adjusted within each literature dataset.")

fit_mixed <- function(df,formula) {
  tryCatch(lme4::glmer(formula,data=df,family=binomial,
                       control=lme4::glmerControl(optimizer="bobyqa",optCtrl=list(maxfun=100000))),
           error=function(e) {message("Mixed model failed: ",conditionMessage(e));NULL})
}
model_all <- fit_mixed(data,correct ~ ai_platform*literature + variable_type + (1|article_id))

data_shared <- filter(data, variable_id %in% shared)
model_shared <- fit_mixed(data_shared,
                 correct ~ ai_platform*literature + variable_id + (1|article_id))

extract_model <- function(fit,tag) {
  if(is.null(fit)) return(invisible(NULL))
  coefs <- as.data.frame(summary(fit)$coefficients)
  out <- tibble(term=rownames(coefs),estimate=coefs$Estimate,
                std_error=coefs$`Std. Error`,z=coefs$`z value`,p_value=coefs$`Pr(>|z|)`) %>%
    mutate(odds_ratio=exp(estimate),or_low=exp(estimate-1.96*std_error),
           or_high=exp(estimate+1.96*std_error))
  save_table(out,paste0("Table_",tag,"_Mixed_model_OR"),
       "ORs and 95% Wald CIs; interaction terms are effects on the log-odds scale. Check reference factor levels.")

  em <- emmeans::emmeans(fit,~ai_platform|literature, weights="proportional")
  pred <- as.data.frame(summary(em,type="response"))
  save_table(pred,paste0("Table_",tag,"_Adjusted_predictions"),
             "Model-based probabilities; interpretation depends on covariate averaging and reference weighting.")
  contrasts <- as.data.frame(summary(pairs(em,adjust="holm"),infer=c(TRUE,TRUE)))
  save_table(contrasts,paste0("Table_",tag,"_Adjusted_LLM_contrasts"),
             "Pairwise LLM comparisons on log-odds scale within literature group; Holm correction.")
  sink(file.path(root,"Diagnostics",paste0(tag,"_model_diagnostics.txt")))
  print(summary(fit));cat("\nSINGULAR FIT:\n");print(lme4::isSingular(fit))
  cat("\nAdjusted contrast interpretations use model-specific baselines.\n")
  sink()
  invisible(NULL)
}
extract_model(model_all,"08_All_variables")
extract_model(model_shared,"09_Shared_variables")

interaction_test <- function(df,fit,full_tag) {
  if (is.null(fit)) return(NULL)
  no_interaction <- fit_mixed(df,update(formula(fit),. ~ . - ai_platform:literature))
  if (is.null(no_interaction)) return(NULL)
  cmp <- as.data.frame(anova(no_interaction,fit,test="Chisq"))
  cmp$model <- rownames(cmp)
  save_table(cmp,paste0("Table_",full_tag,"_Interaction_test"),
             "Likelihood ratio test of whether including LLM x literature improves the fit.")
  invisible(cmp)
}
interaction_test(data,model_all,"10_All")
interaction_test(data_shared,model_shared,"11_Shared")

separation_audit <- data_shared %>%
  dplyr::group_by(variable_id) %>%
  dplyr::summarise(n = dplyr::n(), correct_n = sum(correct == 1),
                   incorrect_n = sum(correct == 0),
                   accuracy_percent = 100 * correct_n / n, .groups = "drop")
save_table(separation_audit, "Table_20_Separation_audit",
           "Complete separation: no observed incorrect extraction for a variable across all LLMs and both datasets.")

model_shared_random_variable <- fit_mixed(
  data_shared,
  correct ~ ai_platform * literature + (1 | article_id) + (1 | variable_id)
)
if (!is.null(model_shared_random_variable)) {
  extract_model(model_shared_random_variable, "20_Shared_Random_variable")
  interaction_test(data_shared, model_shared_random_variable,
                   "20_Shared_Random_variable")
}

fields_with_errors <- separation_audit %>%
  dplyr::filter(incorrect_n > 0) %>% dplyr::pull(variable_id)
data_shared_nonperfect <- data_shared %>%
  dplyr::filter(variable_id %in% fields_with_errors) %>%
  droplevels()

if (length(fields_with_errors) >= 2 &&
    dplyr::n_distinct(data_shared_nonperfect$correct) == 2) {
  model_shared_nonperfect <- fit_mixed(
    data_shared_nonperfect,
    correct ~ ai_platform * literature + variable_id + (1 | article_id)
  )
  if (!is.null(model_shared_nonperfect)) {
    extract_model(model_shared_nonperfect, "21_Shared_Nonperfect_fields")
    interaction_test(data_shared_nonperfect, model_shared_nonperfect,
                     "21_Shared_Nonperfect_fields")
  }
  save_table(data_shared_nonperfect %>%
               dplyr::group_by(literature, ai_platform) %>%
               dplyr::summarise(n = dplyr::n(), correct_n = sum(correct),
                                accuracy_percent = 100 * mean(correct),
                                .groups = "drop"),
             "Table_21_Nonperfect_descriptive_accuracy")
}

free <- filter(data,variable_type=="free_text") %>%
  mutate(free_text_outcome=factor(free_text_outcome,
      levels=c("Correct","Incorrect","False/fabricated","Missing")))
free_counts <- free %>% count(literature,ai_platform,free_text_outcome,name="n") %>%
  group_by(literature,ai_platform) %>% mutate(percent=round(n/sum(n)*100,1)) %>% ungroup()
save_table(free_counts,"Table_12_Free_text_error_types")
p3 <- ggplot(free_counts,aes(x=ai_platform,y=percent,fill=free_text_outcome)) +
  geom_col(colour="white",linewidth=.25,width=.7) +
  facet_wrap(~literature,nrow=1) +
  scale_fill_manual(values=c("#FFFFFF","#B3B3B3","#525252","#D9D9D9")) +
  labs(x="LLM",y="Free-text extractions (%)",fill="Outcome") + plot_theme() +
  theme(panel.grid=element_blank())
save_figure(p3,"Figure_03_Free_text_outcomes")

error_models <- list()
for(err in c("missing","hallucinated","wrong_context","incorrect")) {
  d <- data %>% mutate(error_flag=as.integer(evaluation==err))
  events <- sum(d$error_flag)
  if(events<30) {
    message("Skipping error model for ",err,": only ",events," events.")
    next
  }
  fit <- fit_mixed(d,error_flag ~ ai_platform+literature+variable_type+(1|article_id))
  if(!is.null(fit)) {
    error_models[[err]] <- fit
    extract_model(fit,paste0("13_Error_",err))
  }
}

numeric_df <- data %>% filter(variable_type=="numerical") %>%
  mutate(hn=suppressWarnings(as.numeric(human_numeric)),
         an=suppressWarnings(as.numeric(ai_numeric)),
         absolute_error=abs(an-hn),
         has_numeric_pair=is.finite(hn)&is.finite(an))
save_table(numeric_df %>% group_by(literature,variable_id,ai_platform) %>%
  summarise(all_items=n(),valid_pairs=sum(has_numeric_pair),
            pair_completeness_pct=round(100*mean(has_numeric_pair),1),
            mean_absolute_error=if (sum(has_numeric_pair)) mean(absolute_error[has_numeric_pair]) else NA_real_,
            median_absolute_error=if(sum(has_numeric_pair)) median(absolute_error[has_numeric_pair]) else NA_real_,
            .groups="drop"),"Table_14_Numeric_absolute_errors",
  "Interpret separately by variable/unit. Missing or non-numeric pairs are excluded from absolute-error summaries, NOT from accuracy.")

complete_numeric_wide <- function(df) {
  wide <- df %>%
    dplyr::select(item_id, ai_platform, absolute_error) %>%
    tidyr::pivot_wider(names_from = ai_platform, values_from = absolute_error)
  for (model in platform_levels) {
    if (!model %in% names(wide)) wide[[model]] <- rep(NA_real_, nrow(wide))
  }
  wide %>% tidyr::drop_na(tidyselect::all_of(platform_levels))
}

friedman_results <- purrr::map_dfr(levels(data$literature),function(lit){
  vars <- unique(as.character(filter(numeric_df,literature==lit)$variable_id))
  purrr::map_dfr(vars,function(v){
    d <- numeric_df %>% filter(literature==lit,variable_id==v,has_numeric_pair) %>%
      complete_numeric_wide()
    if(nrow(d)<5) return(tibble(literature=lit,variable_id=v,n_complete=nrow(d),
                               statistic=NA_real_,p_value=NA_real_))
    mat <- as.matrix(d[,platform_levels])
    if(all(apply(mat,1,function(z) length(unique(z))==1)))
      return(tibble(literature=lit,variable_id=v,n_complete=nrow(d),statistic=0,p_value=1))
    test <- suppressWarnings(stats::friedman.test(mat))
    tibble(literature=lit,variable_id=v,n_complete=nrow(d),
           statistic=unname(test$statistic),p_value=test$p.value)
  })
}) %>% group_by(literature) %>% mutate(p_holm=p.adjust(p_value,"holm")) %>% ungroup()
save_table(friedman_results,"Table_15_Friedman_numeric_errors",
           "Each row tests a single variable in one literature dataset, with >=5 complete matched items; adjusted p-value within dataset.")

wilcoxon_results <- purrr::map_dfr(seq_len(nrow(friedman_results)),function(i) {
  rr <- friedman_results[i,]
  if(is.na(rr$p_holm) || rr$p_holm>=.05) return(tibble())
  d <- numeric_df %>% filter(literature==rr$literature,variable_id==rr$variable_id,
                             has_numeric_pair) %>%
    complete_numeric_wide()
  out <- purrr::map_dfr(pairs,function(ab){
    delta <- d[[ab[1]]]-d[[ab[2]]]
    if(all(delta==0)) p <- 1 else p <- tryCatch(
      suppressWarnings(wilcox.test(d[[ab[1]]],d[[ab[2]]],paired=TRUE,exact=FALSE)$p.value),
      error=function(e) NA_real_)
    tibble(model_1=ab[1],model_2=ab[2],n_complete=nrow(d),
           median_paired_error_difference=median(delta),p_value=p)
  })
  out %>% mutate(literature=as.character(rr$literature),variable_id=as.character(rr$variable_id),
                 p_holm=p.adjust(p_value,"holm"))
})
if(nrow(wilcoxon_results)) save_table(wilcoxon_results,"Table_15B_Wilcoxon_numeric_posthoc",
 "Exploratory tests only for variables with Holm-adjusted significant Friedman results; correction across six pairs per variable.")

absence_candidates <- data %>%
  mutate(human_text=tolower(trimws(as.character(human_value))),
         likely_absent = is.na(human_value) |
           human_text %in% c("not recovered","not reported","not available","nr","n/a","")) %>%
  filter(likely_absent) %>%
  select(literature,pdf_id,variable_id,ai_platform,human_value,ai_value,evaluation)
save_table(absence_candidates,"Supplement_02_Possibly_absent_reference",
           "AUDIT ONLY. Do not infer true source absence from a blank human_numeric. Check articles and explicitly coded human_value.")

shared_summary <- data_shared %>% group_by(literature,ai_platform) %>%
  group_modify(~cluster_accuracy(.x,B)) %>% ungroup() %>%
  mutate(across(c(accuracy,low,high),~round(100*.x,1)))
save_table(shared_summary,"Table_16_Shared_variable_accuracy")
p4 <- ggplot(shared_summary,aes(ai_platform,accuracy,shape=literature,group=literature))+
  geom_point(position=position_dodge(width=.3),size=2.5)+
  geom_errorbar(aes(ymin=low,ymax=high),position=position_dodge(width=.3),width=.12)+
  scale_y_continuous(limits=c(0,100),breaks=seq(0,100,20))+
  labs(x="LLM",y="Correct shared-variable extractions (%)",shape="Literature type")+plot_theme()
save_figure(p4,"Figure_04_Shared_variable_accuracy")

heat_type <- data %>%
  group_by(literature, variable_type, ai_platform) %>%
  summarise(n = n(), n_correct = sum(correct),
            accuracy_pct = round(100 * n_correct / n, 1), .groups = "drop")
save_table(heat_type, "Table_17_Heatmap_accuracy_by_type",
           "Each tile: percentage correct. n includes all evaluated items; descriptive only.")

p_heat_type <- ggplot(heat_type,
     aes(x = ai_platform, y = variable_type, fill = accuracy_pct)) +
  geom_tile(colour = "white", linewidth = .8) +
  geom_text(aes(label = paste0(sprintf("%.1f", accuracy_pct), "%\n(n=", n, ")")),
            size = 3.15, lineheight = .9) +
  facet_wrap(~literature, nrow = 1) +
  scale_fill_viridis_c(limits = c(0,100), option = "C", direction = -1,
                       name = "Correct (%)", na.value = "grey90") +
  labs(x = "LLM", y = "Variable type") +
  coord_equal() + plot_theme() +
  theme(panel.grid = element_blank(),
        axis.text.x = element_text(angle = 0, hjust = .5),
        legend.position = "right")
save_figure(p_heat_type, "Figure_05_Heatmap_accuracy_by_type", width = 9, height = 4.1)

heat_shared <- data %>%
  filter(variable_id %in% shared) %>%
  group_by(literature, variable_id, ai_platform) %>%
  summarise(n = n(), n_correct = sum(correct),
            accuracy_pct = round(100 * n_correct / n, 1), .groups = "drop") %>%
  mutate(variable_id = factor(variable_id, levels = rev(sort(shared))))
save_table(heat_shared, "Table_18_Heatmap_shared_variable_accuracy",
           "Each tile: accuracy across articles, for a shared variable and LLM. Small n: interpret cautiously.")

p_heat_shared <- ggplot(heat_shared,
       aes(x = ai_platform, y = variable_id, fill = accuracy_pct)) +
  geom_tile(colour = "white", linewidth = .4) +
  geom_text(aes(label = sprintf("%.0f", accuracy_pct)), size = 2.5) +
  facet_wrap(~literature, nrow = 1) +
  scale_fill_viridis_c(limits = c(0,100), option = "C", direction = -1,
                       name = "Correct (%)", na.value = "grey90") +
  labs(x = "LLM", y = "Shared extraction variable") +
  plot_theme() + theme(panel.grid = element_blank(), legend.position = "right",
                      axis.text.y = element_text(size = 8))
save_figure(p_heat_shared, "Figure_06_Heatmap_shared_variable_accuracy",
            width = 9.5, height = max(6, 0.37 * length(shared) + 1.8))

heat_errors <- free %>%
  group_by(literature, ai_platform, free_text_outcome, .drop = FALSE) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(literature, ai_platform) %>%
  mutate(total = sum(n), percent = if_else(total > 0,
         round(100 * n / total, 1), NA_real_)) %>% ungroup()
save_table(heat_errors, "Table_19_Heatmap_free_text_outcomes",
           "Each cell: percent of ALL free-text extractions; the four outcomes sum to 100% per LLM and dataset.")

p_heat_errors <- ggplot(heat_errors,
       aes(x = ai_platform, y = free_text_outcome, fill = percent)) +
  geom_tile(colour = "white", linewidth = .8) +
  geom_text(aes(label = ifelse(is.na(percent), "NA",
                               paste0(sprintf("%.1f", percent), "%"))), size = 3) +
  facet_wrap(~literature, nrow = 1) +
  scale_fill_viridis_c(limits = c(0,100), option = "C", direction = -1,
                       name = "Share (%)", na.value = "grey90") +
  labs(x = "LLM", y = "Free-text evaluation outcome") +
  plot_theme() + theme(panel.grid = element_blank(), legend.position = "right")
save_figure(p_heat_errors, "Figure_07_Heatmap_free_text_outcomes", width = 9, height = 4.5)

capture.output(sessionInfo(),file=file.path(root,"Diagnostics","R_session_info.txt"))
writeLines(c(
 "ANALYSIS NOTES / BEFORE PUBLICATION",
 "1. Primary endpoint: correct vs non-correct, from your original human evaluation.",
 "2. Article-level bootstrap CIs describe clustering, not independent extraction items.",
 "3. Cochran Q and McNemar are matched-item tests but do not handle within-article",
 "   correlation across multiple items; base conclusions mainly on mixed models.",
 "4. Shared-variable analyses reduce (do not eliminate) literature confounding.",
 "5. Low event frequencies, separation, and singular glmer fits require review.",
 "6. Numerical error statistics exclude unparseable/missing pairs and can be biased.",
 "7. Do not claim causation or human reference infallibility.",
 "8. Use Excel tables as editable working masters; place tables into the manuscript",
 "   in the journal's preferred editable document format, not as table screenshots.",
 "9. Final figure legends and Bioinformatics alt text belong in the manuscript.",
 "10. Full Excel tables may exceed printable preview size; image tables show first rows.",
 "11. Figures use high-resolution TIFF (1200 dpi) and PNG (300 dpi), white backgrounds.",
 "12. Correct recognition of truly absent gold-standard information needs a separate",
 "    manual reference-availability audit before quantitative analysis."
),file.path(root,"README_Interpretation.txt"))
message("DONE: inspect the Results folder, especially Tables_Excel and Diagnostics.")
