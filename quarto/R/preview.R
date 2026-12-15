#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                                  ┏┓┳┓┳┓┏┓┳┓                                  #
#                                  ┃┃┣┛┃┃┣ ┣┛                                  #
#                                  ┗┛┛╰┻┛┗┛┛╰                                  #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#              Publication order for numbered tables and figures               #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Order the supplementary material for publication
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Keep only table and figure entries from the inventory
publication_entries <- function(entries) {
  numbered <- Filter(function(e) e$type %in% c("table", "figure"), entries)

  # 1.2 List tables before figures and sort each group by numeric identifier
  type <- vapply(numbered, "[[", "", "type")
  number <- as.integer(substring(vapply(numbered, "[[", "", "id"), 2L))
  numbered[order(match(type, c("table", "figure")), number)]
}
