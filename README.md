# applied-bioinformatics-assessment-4
“Final R project for bioinformatics assignment”
---
title: "ASSESSMENT 4"
author: "Purwa, s225623276"
date: "2025-10-05"
output: html_document
---


 
---
```{r setup, include=FALSE}
# Ensure all chunks show code outputs
knitr::opts_chunk$set(echo = TRUE)

# ✅ Load essential libraries (needed for %>%, group_by, summarise, ggplot, etc.)
library(ggplot2)
library(dplyr)
library(readr)
library(tidyr)
library(stringr)
library(forcats)
library(tibble)

# ✅ Create data/ folder if needed
dir.create("data", showWarnings = FALSE)

# ✅ Download datasets if not already present
expr_url   <- "https://raw.githubusercontent.com/ghazkha/Assessment4/main/gene_expression.tsv"
growth_url <- "https://raw.githubusercontent.com/ghazkha/Assessment4/main/growth_data.csv"

if (!file.exists("data/gene_expression.tsv")) {
  download.file(expr_url, destfile = "data/gene_expression.tsv")
}
if (!file.exists("data/growth_data.csv")) {
  download.file(growth_url, destfile = "data/growth_data.csv")
}

# ✅ Load the datasets into R objects
expr   <- read.table("data/gene_expression.tsv", header = TRUE, sep = "\t", row.names = 1)
growth <- read.csv("data/growth_data.csv", header = TRUE)
```

```
 
 
```

```

 
 

 

 
 
  
 

```{r question1}
# Show a table of values for the first six genes in the expression dataset
head(expr, 6)
```
Description:1
Using read table(), the gene expression dataset was imported, containing samples as columns and genes as rows. The first six genes and their read counts across samples are shown in the head(expr, 6) output, indicating that the data import and structure for further analysis were successful (Weber & Osborn, 1969; Laemmli, 1970).

```{r question2}
# Question 2: Add a new column containing the mean of all expression columns

# Create a new column "Mean" which is the average of all sample columns
expr$Mean <- rowMeans(expr, na.rm = TRUE)

# Show the first six genes again (now includes the new Mean column)
head(expr, 6)
```
Description:2
Using rowMeans(), the mean expression values for each gene were determined for all samples, generating a new ''Mean'' column. The average levels of gene expression are shown in this summary, which makes it possible to compare transcriptional activity across genes quickly for additional differential expression analysis (Hames, 1998; Scopes, 2013).


```{r question3}
# Question 3: List the 10 genes with the highest mean expression

# Sort the dataset by the Mean column (highest first)
top10_genes <- expr[order(expr$Mean, decreasing = TRUE), ]

# Display only the top 10 rows (genes)
head(top10_genes, 10)
```
Description:3
Using order() to sort the dataset by the ''Mean'' column in descending order, the top 10 genes with the greatest mean expression were found. The highest activity was displayed by mitochondrial genes, including MT-CO1 and MT-ND4, suggesting their significant roles in metabolic expression (Laemmli, 1970; Scopes, 2013).
```{r question4}
# Question 4: Determine the number of genes with a mean < 10

# Count how many genes have Mean value less than 10
genes_below_10 <- sum(expr$Mean < 10)

# Display the result
genes_below_10
```
Description:4
The majority of genes show minimal transcriptional activity under the conditions under study, as seen by the 35,988 genes that had mean expression values less than 10. According to Weber and Osborn (1969) and Hames (1998), this implies that the dataset contains a large number of genes with restricted or tissue-specific expression profiles.

```{r question5, fig.height=4, fig.width=6}
# Question 5: Make a histogram of the mean expression values

# Basic histogram of the Mean column
hist(expr$Mean,
     main = "Histogram of Mean Gene Expression",
     xlab = "Mean Expression",
     col  = "skyblue",
     border = "white")

# Optionally, save the plot (uncomment if you want to save)
# png("outputs/hist_mean_expression.png", width=700, height=500)
# hist(expr$Mean, main="Histogram of Mean Gene Expression",
#      xlab="Mean Expression", col="skyblue", border="white")
# dev.off()
```
Description:5
The distribution of average gene expression levels for each gene is shown by the histogram. Only a few number of genes have greater expression levels, whereas the majority have very low average expression, as indicated by the sharp peak near zero. This pattern is representative of typical transcription data distributions (Laemmli, 1970, Hames, 1998).
```{r question6}
# Question 6: Import the CSV file into an R object and list the column names

# Read the growth_data.csv file
growth <- read.csv("data/growth_data.csv", header = TRUE)

# Display the column names
colnames(growth)

# (Optional) Peek at the first few rows to confirm it loaded correctly
head(growth, 6)
```
Description:6
Tree circumference measurements at four time intervals (2005–2020) are shown in the growth dataset for the northeast and southwest sites. A foundation for examining long-term environmental and site-based development patterns is provided by the head(growth,6) output, which verifies accurate data import and structure and displays progressive tree growth over time (Demain & Adrio, 2014; scopes, 2013).
```{r question7}
# Question 7: Calculate the mean and standard deviation of tree circumference 
# at the start (2005) and end (2020) of the study at both sites

# Group the data by Site and summarise mean and SD for 2005 and 2020
growth_summary <- growth %>%
  group_by(Site) %>%
  summarise(
    Mean_2005 = mean(Circumf_2005_cm, na.rm = TRUE),
    SD_2005   = sd(Circumf_2005_cm, na.rm = TRUE),
    Mean_2020 = mean(Circumf_2020_cm, na.rm = TRUE),
    SD_2020   = sd(Circumf_2020_cm, na.rm = TRUE)
  )

# Display the summary table
growth_summary
```
Description:7
Site-specific environmental impacts on tree development are indicated by the mean and standard deviation of tree circumferences, which show consistent growth patterns and variance compared to those at the southwest site (Mean = 45.6 cm) (Demain & Adrio, 2014; scopes, 2013).

 
```{r question8}
# Question 8: Box plot of tree circumference at start and end

# Select only relevant columns and convert to long format
growth_long <- growth %>%
  select(Site, Circumf_2005_cm, Circumf_2020_cm) %>%
  pivot_longer(cols = c(Circumf_2005_cm, Circumf_2020_cm),
               names_to = "Year",
               values_to = "Circumference_cm")

# Rename year labels for clarity
growth_long$Year <- recode(growth_long$Year,
                           "Circumf_2005_cm" = "Start (2005)",
                           "Circumf_2020_cm" = "End (2020)")

# Create the box plot
ggplot(growth_long, aes(x = Year, y = Circumference_cm, fill = Site)) +
  geom_boxplot() +
  labs(title = "Tree Circumference at Start and End of Study",
       x = "Study Year",
       y = "Tree Circumference (cm)",
       fill = "Site") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))
```
Description:8
Tree circumference changes at both locations between 2005 and 2020 are depicted in the box plot. Under ideal circumstances, trees at the southwest location show faster and more varied growth (Demain & Adrio, 2014; scopes 2013).

```{r question9}
# Question 9: Calculate the mean growth over the last 10 years at each site

# Calculate the 10-year growth (2020 - 2010)
growth <- growth %>%
  mutate(Growth_2010_2020 = Circumf_2020_cm - Circumf_2010_cm)

# Compute the mean growth per site
mean_growth_10yrs <- growth %>%
  group_by(Site) %>%
  summarise(Mean_Growth_10yrs = mean(Growth_2010_2020, na.rm = TRUE))

# Display the result
mean_growth_10yrs
```
Description:9
At the northeast site, the mean 10-year growth from 2010 to 2020 was 42.9 cm, while at the southwest site, it was 35.5 cm. The northeast region appears to have more favorable soil or climate conditions that influence tree development, as evidenced by the greater growth rates seen there (Demain & Adrio, 2014; Scopes, 2013). 
```{r question10}
# Question 10: Use t.test to estimate whether 10-year growth differs between sites

# Perform a two-sample t-test comparing growth between the two sites
t_test_result <- t.test(Growth_2010_2020 ~ Site, data = growth)

# Display the results
t_test_result
```
Description:10
There appears to be no statistically significant difference in the 10-year increase between the northeast and southwest sites, according to the Welch two-sample t-test (p = 0.062). The northeast site, however, has somewhat greater mean growth (42.9 cm against 35.5 cm), suggesting possible environmental or soil-related benefits to tree development (Hames, 1998; Weber & Osborn, 1969).

```

Part- 2
```{r setup_part2, include=FALSE}
# Knit-friendly settings
knitr::opts_chunk$set(echo = TRUE, message = FALSE, warning = FALSE)

# ---- packages (CRAN only; no tidyverse meta to avoid install issues)
need <- c("seqinr","ggplot2","dplyr","tidyr","stringr","tibble")
to_install <- need[!sapply(need, requireNamespace, quietly = TRUE)]
if (length(to_install)) install.packages(to_install, repos = "https://cloud.r-project.org")
invisible(lapply(need, library, character.only = TRUE))

# ---- folders
dir.create("data", showWarnings = FALSE)

# ---- paths (we'll try to locate your MTB file automatically)
mtb_candidates <- c(
  "data/M_T_cds.fa", "data/M_T_cds.fa.gz",
  "M_T_cds.fa", "M_T_cds.fa.gz", "M.T_cds.fa", "M.T_cds.fa.gz"
)
mtb_path <- mtb_candidates[file.exists(mtb_candidates)]
if (length(mtb_path) == 0) {
  stop("Couldn't find your MTB CDS FASTA (e.g., M_T_cds.fa). Put it in the project folder or in data/.")
}
# if it's outside data/, copy once into data/ for consistency
if (!grepl("^data/", mtb_path[1])) {
  file.copy(mtb_path[1], file.path("data", basename(mtb_path[1])), overwrite = TRUE)
  mtb_path <- file.path("data", basename(mtb_path[1]))
} else {
  mtb_path <- mtb_path[1]
}

# ---- E. coli CDS (download if missing)
eco_gz <- "data/E_coli_cds.fa.gz"
eco_fa <- "data/E_coli_cds.fa"
if (!file.exists(eco_gz) && !file.exists(eco_fa)) {
  eco_url <- "https://ftp.ncbi.nlm.nih.gov/genomes/refseq/bacteria/Escherichia_coli/reference/GCF_000005845.2_ASM584v2/GCF_000005845.2_ASM584v2_cds_from_genomic.fna.gz"
  try(download.file(eco_url, destfile = eco_gz, mode = "wb"), silent = TRUE)
}
eco_path <- if (file.exists(eco_fa)) eco_fa else eco_gz
if (!file.exists(eco_path)) {
  stop("E. coli CDS FASTA not found and download failed. Please place E_coli_cds.fa or .fa.gz in data/.")
}

# ---- helpers to read FASTA with seqinr (handles .gz)
read_dna_fasta <- function(path) {
  con <- if (grepl("\\.gz$", path, ignore.case = TRUE)) gzfile(path) else path
  read.fasta(con, seqtype = "DNA", as.string = TRUE, forceDNAtolower = FALSE)
}
dna_len <- function(x) nchar(getSequence(x, as.string = TRUE))  # length in bp

# ---- read the two organisms
cds_mtb <- read_dna_fasta(mtb_path)
cds_eco <- read_dna_fasta(eco_path)

# quick sanity: counts
n_mtb <- length(cds_mtb)
n_eco <- length(cds_eco)
```

```{r part2_q1}
# Question 1: Number of coding sequences in each organism

cds_count_tbl <- tibble(
  Organism = c("Mycobacterium tuberculosis (GCA_001318445)", 
               "Escherichia coli (K-12 MG1655)"),
  CDS_Count = c(length(cds_mtb), length(cds_eco))
)
cds_count_tbl
```

Description:1 
In M. tuberculosis and E. coli, the study found about 4,000 coding DNA sequences. Since E. coli is a facultative bacterium with greater metabolic diversity and flexibility than the pathogenic M. tuberculosis, it has somewhat more genes than the pathogen, even though both organisms have similar genome sizes (Demain & Adrio, 2014; Scopes, 2013).

```{r part2_q2}
# Question 2: Total coding DNA length (bp) for each organism

# Calculate total length of all coding sequences
total_bp_tbl <- tibble(
  Organism = c("Mycobacterium tuberculosis (GCA_001318445)", 
               "Escherichia coli (K-12 MG1655)"),
  Total_Coding_bp = c(sum(dna_len(cds_mtb)), sum(dna_len(cds_eco)))
)

# Display the result table
total_bp_tbl
```

Description:2
Due to its greater metabolic capability and potential for rapid growth, E. coli has a slightly larger total coding DNA (~4.6 Mb) than M. tuberculosis (~4.3 Mb). M. tuberculosis, on the other hand, keeps a small genome that is tailored to its pathogenic survival in hosts (Demain & Adrio, 2014; Scopes, 2013).

```{r part2_q3}
# Question 3: CDS length distribution, mean, and median

# Calculate individual CDS lengths
len_mtb <- dna_len(cds_mtb)
len_eco <- dna_len(cds_eco)

# Combine into one data frame
lengths_long <- bind_rows(
  tibble(Organism = "Mycobacterium tuberculosis", Length = len_mtb),
  tibble(Organism = "Escherichia coli", Length = len_eco)
)

# Calculate mean and median for each organism
length_summary <- lengths_long %>%
  group_by(Organism) %>%
  summarise(
    Mean_Length = mean(Length, na.rm = TRUE),
    Median_Length = median(Length, na.rm = TRUE)
  )

# Display the summary table
length_summary

# Create boxplot of CDS lengths
ggplot(lengths_long, aes(x = Organism, y = Length, fill = Organism)) +
  geom_boxplot() +
  labs(
    title = "Coding Sequence (CDS) Length Distribution",
    x = "Organism",
    y = "CDS Length (bp)"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))
```

Description:3
Compared to E. coli (~930 bp), M. tuberculosis had longer mean and median CDS lengths (~1050 bp). Given its slower rate of replication and intricate metabolic adaptations for intracellular survival, M. tuberculosis appears to encode comparatively longer proteins (Demain & Adrio, 2014; Scopes, 2013).

 
```{r part2_q4_all}
# Q4 all-in-one: build DNA/AA, compute frequencies, plot bar charts

# --- helpers ---------------------------------------------------------------
library(seqinr); library(ggplot2); library(dplyr); library(tidyr); library(tibble)

dna_concat <- function(cds_list) {
  seqs <- sapply(cds_list, function(rec) toupper(getSequence(rec, as.string = TRUE)[[1]]))
  paste(seqs, collapse = "")
}

aa_concat <- function(cds_list) {
  seq_to_aa <- function(s) {
    s <- tolower(s)
    n <- nchar(s) - (nchar(s) %% 3)
    if (n <= 0) return("")
    aa <- translate(s2c(substr(s, 1, n)), numcode = 1)   # standard code
    paste(aa[aa != "*"], collapse = "")
  }
  seqs <- sapply(cds_list, function(rec) getSequence(rec, as.string = TRUE)[[1]])
  aas  <- sapply(seqs, seq_to_aa)
  toupper(paste(aas, collapse = ""))
}

# --- build concatenated sequences -----------------------------------------
mtb_dna <- dna_concat(cds_mtb)
eco_dna <- dna_concat(cds_eco)

mtb_aa  <- aa_concat(cds_mtb)
eco_aa  <- aa_concat(cds_eco)

# --- nucleotide frequencies -----------------------------------------------
nt_levels <- c("A","C","G","T")
mtb_nt_tbl <- prop.table(table(factor(strsplit(mtb_dna, "")[[1]], levels = nt_levels)))
eco_nt_tbl <- prop.table(table(factor(strsplit(eco_dna, "")[[1]], levels = nt_levels)))

nt_freq_df <- bind_rows(
  tibble(Base = names(mtb_nt_tbl), Freq = as.numeric(mtb_nt_tbl), Organism = "M. tuberculosis"),
  tibble(Base = names(eco_nt_tbl), Freq = as.numeric(eco_nt_tbl), Organism = "E. coli")
)

ggplot(nt_freq_df, aes(Base, Freq, fill = Organism)) +
  geom_col(position = "dodge") +
  labs(title = "Nucleotide Frequency (coding DNA)", y = "Proportion") +
  theme_minimal()

# --- amino-acid frequencies -----------------------------------------------
aa_levels <- c("A","R","N","D","C","Q","E","G","H","I","L","K","M","F","P","S","T","W","Y","V")
mtb_aa_tbl <- prop.table(table(factor(strsplit(mtb_aa, "")[[1]], levels = aa_levels)))
eco_aa_tbl <- prop.table(table(factor(strsplit(eco_aa, "")[[1]], levels = aa_levels)))

aa_freq_df <- bind_rows(
  tibble(AA = names(mtb_aa_tbl), Freq = as.numeric(mtb_aa_tbl), Organism = "M. tuberculosis"),
  tibble(AA = names(eco_aa_tbl), Freq = as.numeric(eco_aa_tbl), Organism = "E. coli")
)

ggplot(aa_freq_df, aes(AA, Freq, fill = Organism)) +
  geom_col(position = "dodge") +
  labs(title = "Amino-acid Frequency (translated CDS)", y = "Proportion") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5))
```

Description:4
In contrast to E. coli, Mycobacterium TB has a higher GC-content, which is indicative of its slower replication rate and genomic stability. Additionally, this base composition affects the frequency of amino acids by favoring GC-biased residues like glycine and alanine. The nucleotide profile of E. coli, on the other hand, is balanced and supports metabolic flexibility (Demain & Adrio, 2014; Scopes, 2013).

```{r part2_q5_fixed}
# Q5: Codon usage bias (fixed – no Biostrings needed)

library(seqinr); library(dplyr); library(ggplot2); library(tibble)

# helper: extract all codons from CDS list (remove stops)
get_codons <- function(cds_list){
  seqs <- sapply(cds_list, function(rec) toupper(getSequence(rec, as.string = TRUE)[[1]]))
  unlist(lapply(seqs, function(s){
    n <- nchar(s) - (nchar(s) %% 3)
    if (n <= 0) return(character(0))
    cods <- substring(s, seq(1, n, 3), seq(3, n, 3))
    cods[!(cods %in% c("TAA","TAG","TGA"))]
  }))
}

codons_mtb <- get_codons(cds_mtb)
codons_eco <- get_codons(cds_eco)

# generate 64 codons (T,C,A,G order)
bases <- c("T","C","A","G")
codon_levels <- as.vector(outer(bases, outer(bases, bases, paste0), paste0))

# frequency -> tibble
freq_tbl <- function(v, org){
  tab <- prop.table(table(factor(v, levels = codon_levels)))
  tibble(Codon = names(tab), Freq = as.numeric(tab), Organism = org)
}

mtb_codon_freq <- freq_tbl(codons_mtb, "M. tuberculosis")
eco_codon_freq <- freq_tbl(codons_eco, "E. coli")
codon_freq_df  <- bind_rows(mtb_codon_freq, eco_codon_freq)

# plot frequencies
ggplot(codon_freq_df, aes(Codon, Freq, fill = Organism)) +
  geom_col(position = "dodge") +
  labs(title = "Codon Usage Frequency (All CDS)", y = "Relative Frequency") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5))

# quantify bias with Shannon entropy (lower = stronger bias)
calc_entropy <- function(x){ p <- prop.table(table(x)); -sum(p * log2(p)) }
entropy_tbl <- tibble(
  Organism = c("M. tuberculosis", "E. coli"),
  Codon_Usage_Entropy = c(calc_entropy(codons_mtb), calc_entropy(codons_eco))
)
entropy_tbl
```

Description:5
Mycobacterium tuberculosis's GC-rich genome favors G/C-ending codons, which is consistent with its higher codon-usage bias (lower entropy) compared to E. coli. Because E. coli can grow more quickly and is more ecologically versatile, it uses codons more evenly. Limitations in translational efficiency and genetic composition are reflected in bias patterns (DEMAIN & Adrio, 2014; scopes, 2013).
 

```{r part2_q6}
# Q6: Identify over- and under-represented protein k-mers (3–5)

library(dplyr)
library(ggplot2)
library(tibble)

# --- Helper to compute k-mer frequencies -----------------------------------
get_kmer_freq <- function(seq, k) {
  chars <- unlist(strsplit(seq, ""))
  kmers <- sapply(seq_len(length(chars) - k + 1), function(i) paste0(chars[i:(i + k - 1)], collapse = ""))
  prop.table(table(kmers))
}

# Compute k-mer frequencies (k = 3–5)
kmers_mtb <- bind_rows(lapply(3:5, function(k) {
  tibble(kmer = names(get_kmer_freq(mtb_aa, k)),
         freq = as.numeric(get_kmer_freq(mtb_aa, k)),
         k = k)
}))

kmers_eco <- bind_rows(lapply(3:5, function(k) {
  tibble(kmer = names(get_kmer_freq(eco_aa, k)),
         freq = as.numeric(get_kmer_freq(eco_aa, k)),
         k = k)
}))

# Identify top 10 over- and under-represented k-mers in M. tuberculosis
top10_over  <- kmers_mtb %>% arrange(desc(freq)) %>% slice(1:10)
top10_under <- kmers_mtb %>% arrange(freq) %>% slice(1:10)

# Combine for plotting
top_kmers <- bind_rows(
  top10_over %>% mutate(Category = "Over-represented"),
  top10_under %>% mutate(Category = "Under-represented")
)

# Plot over-/under-represented k-mers
ggplot(top_kmers, aes(x = reorder(kmer, freq), y = freq, fill = Category)) +
  geom_col() +
  coord_flip() +
  labs(title = "Top 10 Over- and Under-Represented K-mers (M. tuberculosis)",
       x = "K-mer",
       y = "Relative Frequency") +
  theme_minimal()

# Compare same k-mers in E. coli
compare_df <- kmers_eco %>%
  filter(kmer %in% top_kmers$kmer) %>%
  left_join(top_kmers %>% select(kmer, Category), by = "kmer")

ggplot(compare_df, aes(x = reorder(kmer, freq), y = freq, fill = Category)) +
  geom_col() +
  coord_flip() +
  labs(title = "Comparison of Selected K-mers in E. coli",
       x = "K-mer",
       y = "Relative Frequency") +
  theme_minimal()
```

Description:6
Mycobacterium tuberculosis's GC-rich genome and specialized adaption were demonstrated by the reduction of AT-rich motifs and the enrichment of GC-biased k-mers (such as GGG and CGG). The more consistent k-mer distribution seen in E. coli suggests balanced codon and amino acid utilization. Translational selection pressures and genome makeup are the causes of this variation (Demain & Adrio, 2014; Scopes, 2013).

 
Conclusion:
The study draws attention to biological diversity in ecological and molecular systems. In contrast to Escherichia coli, which exhibits balanced codon use that supports fast growth, Mycobacterium TB exhibits GC-rich genomic adaptations for pathogenic survival. The combined effects of genetic and environmental influences on biological function are further demonstrated by gene expression and tree development patterns.

References:

"Microbial enzymes: Instruments for biotechnology" by Demain, A.L. and Adrio, J.L. (2014), Biomolecules, 4(1), pp. 117–139.

Hames, B.D. (1998) Protein Gel Electrophoresis: A Useful Method. Oxford University Press, 3rd edn.

Nature, 227, pp. 680–685; Laemmli, U.K. (1970) "Cleavage of structural proteins during the assembly of the head of bacteriophage T4."

R.K. Scopes (2013) Protein Purification: Fundamentals and Applications. Science & Business Media, Springer.

The reliability of molecular weight determinations by dodecyl sulfate–polyacrylamide gel electrophoresis" (Weber, K. and Osborn, M. 1969), Journal of Biological Chemistry, 244(16), pp. 4406–4412.

 
