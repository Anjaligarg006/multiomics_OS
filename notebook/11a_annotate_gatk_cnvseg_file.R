#Jai Babe Di
# Jai Guru Maa Ji


library(GenomicRanges)
library(CNVRanger)
library(rtracklayer)
library(dplyr)


denoise_sample_list <- list.files("/home/garga7/Anjali_data/CNV_data/Step_15/deep_sequencing/SNV_analysis/gatk_cnv/step_4/209_low_pass/DenoiseReadCounts", recursive = T, full.names = T, pattern = "denoisedCR.tsv")

sample_list1 <- list.files("/home/garga7/Anjali_data/CNV_data/Step_1/input_files", recursive = T, full.names = T, pattern = "bam$")
sample_list1 <- sample_list1[grep("reheadered|duplictaed|low_quality", sample_list1, invert =T)]
# removed three sample that have issue in Denoise read counts
sample_list1 <- sample_list1[grep("24_BM3851483|173_BM3682665|179_BM3682676", sample_list1, invert = T)]
ids <- gsub(".bam","",basename(sample_list1))

file_run <- lapply(1:length(ids), function(x){
  calls <- read.csv(paste0("/home/garga7/Anjali_data/CNV_data/Step_15/deep_sequencing/SNV_analysis/gatk_cnv/step_4/209_low_pass/CallCopyRatioSegments/", ids[x],".clean.called.seg"), skip = 2199,sep = "\t")
  colnames(calls) <- c("chr", "Start", "End", "num_copy_ratio", "Mean_log2", "Call")
  calls$sample_id <- ids[x]
  return(calls) 
})

all_cnv <- do.call(rbind, file_run)

chr_file <- read.delim("~/Anjali_data/CNV_data/Step_15/deep_sequencing/SNV_analysis/canfam4_ref/sequence_report.tsv")

merge_file <- merge(all_cnv, chr_file, by.x = "chr", by.y = "RefSeq.seq.accession", all.x = TRUE)

merge_file<- merge_file[,c(1:7,11)]

merge_file$chr <- paste0("chr",merge_file$Chromosome.name)

merge_file<- merge_file[,-8]
message("merge file done...")

gtf_file <- "/data/COP_LeBlanc/Anjali_data/Methylation_project/step_4/canFam4_ref/canFam4.ncbiRefSeq.gtf.gz"
annotations <- import(gtf_file)

seg_ranges <- GRanges(
  seqnames = merge_file$chr,
  ranges = IRanges(merge_file$Start, merge_file$End),
  strand = "*", # Or use "+" or "-" if strand information is available
  mean_log2 = merge_file$num_copy_ratio,
  calls = merge_file$Mean_log2,
  sample_id = merge_file$sample_id
)

message("seg_ranges done...")
# Find overlaps between seg_ranges and annotations


# Initialize a list to store gene names for each segment
gene_names_list <- vector("list", length(seg_ranges))

# For each overlap, associate the gene names with the corresponding segment
for (i in seq_along(seg_ranges)) {
  # Get the indices of annotations that overlap with the current segment
  # i=1
  overlap_results <- findOverlaps(seg_ranges[i], annotations)
  gene_names_list[[i]] <- unique(annotations$gene_name[subjectHits(overlap_results)])
}

# Add the list of gene names as a metadata column to seg_ranges
mcols(seg_ranges)$gene_name <- gene_names_list

saveRDS(seg_ranges, "~/Anjali_data/CNV_data/Step_15/deep_sequencing/SNV_analysis/gatk_cnv/step_4/output_files/209_samples_gatk_cnv_annoated_seg2.RDS")



df <- as.data.frame(seg_ranges)

# Ensure that 'gene_name' is not a list and contains a string representation
for (i in 1:length(df$seqnames)) {
  # Convert the gene_name to a character vector if it's a list
  df$gene_name[[i]] <- paste0(unlist(df$gene_name[i]), collapse = ";")
}
df$gene_name <- sapply(df$gene_name, unlist)
# Write the dataframe to a CSV file
write.csv(df, "~/Anjali_data/CNV_data/Step_15/deep_sequencing/SNV_analysis/gatk_cnv/step_4/output_files/209_samples_gatk_cnv_annoated_seg2.csv", row.names = FALSE)
