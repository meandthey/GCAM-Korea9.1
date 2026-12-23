usa_chunks <- list.files(
  "R",
  pattern = "^zgcamusa_.*\\.R$"
)

length(usa_chunks)
print(usa_chunks)

# inputs_of("module_gcamusa_L100.Socioeconomics")
# outputs_of("module_gcamusa_L100.Socioeconomics")


# 실제 GCAM-USA 함수명 추출
chunk_names <- ls(
  asNamespace("gcamdata"),
  pattern = "^module_gcamusa_",
  all.names = TRUE
)

length(chunk_names)


dependency <- data.frame(
  chunk = chunk_names,
  inputs = sapply(chunk_names, function(x) {
    paste(inputs_of(x), collapse = "; ")
  }),
  outputs = sapply(chunk_names, function(x) {
    paste(outputs_of(x), collapse = "; ")
  })
)

View(dependency)

write.csv(
  dependency,
  "GCAM_USA_Chunk_Dependency.csv",
  row.names = FALSE
)
g
