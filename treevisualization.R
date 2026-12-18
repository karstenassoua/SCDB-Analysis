find_rpart <- function(x) {
  if (inherits(x, "rpart")) return(x)
  
  if (is.list(x)) {
    preferred <- intersect(
      c("pruned_tree", "pruned", "tree_pruned", "tree", "fit", "model"),
      names(x)
    )
    
    for (nm in preferred) {
      found <- find_rpart(x[[nm]])
      if (!is.null(found)) return(found)
    }
    
    for (i in seq_along(x)) {
      found <- find_rpart(x[[i]])
      if (!is.null(found)) return(found)
    }
  }
  
  NULL
}

for (jid in names(justice_trees)) {
  tree <- find_rpart(justice_trees[[jid]])
  
  if (is.null(tree)) {
    print(list(justice_id = jid, class = class(justice_trees[[jid]]),
               names = names(justice_trees[[jid]])))
    next
  }
  
  justice_name <- unname(justice_names[jid])
  if (is.na(justice_name)) justice_name <- jid
  file_name <- gsub("[^A-Za-z0-9]+", "_", justice_name)
  
  plot_tree_png(
    tree,
    justice_name,
    file.path(tree_output_dir, paste0(file_name, ".png"))
  )
}