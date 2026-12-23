# PRISMA-ScR flow diagram from the logged search counts
source("R/00_setup.R")
cnt <- read.csv("data/scoping_search_counts.csv", stringsAsFactors = FALSE)
n <- function(x) cnt$n[cnt$item == x]
stopifnot(n("Total records identified") == 200 + 40 + 40 + 8 + 2 + 6 + 26,
          n("Records screened (title and abstract)") == n("Total records identified") - n("Duplicates removed"),
          n("Records sought for full assessment") == n("Records screened (title and abstract)") - 50 - 98 - 27 - 39,
          n("Sources included in the synthesis") == n("Reports assessed") - 15 - 12)
bx <- function(id, xmin, xmax, ymin, ymax, txt, fill = "#DCEBF7") data.frame(id, xmin, xmax, ymin, ymax, txt, fill, stringsAsFactors = FALSE)
b <- rbind(
 bx(1, 12, 62, 78, 100, "Records identified (n = 322)\nDatabases: Consensus 200,\nWiley 40, PubMed 40\nWeb search 10; official documents 6\nHand search 26"),
 bx(2, 66, 98, 84, 96, "Duplicates removed\n(n = 35)"),
 bx(3, 12, 62, 62, 76, "Records screened on title and abstract\n(n = 287)"),
 bx(4, 66, 98, 56, 82, "Records excluded (n = 214)\nBefore 2020: 50\nNot about Ghana: 98\nNot about vegetables: 27\nPubMed, off topic: 39"),
 bx(5, 12, 62, 40, 54, "Records sought for full assessment\n(n = 73); not retrieved (n = 0)"),
 bx(6, 66, 98, 32, 54, "Excluded after assessment\n(n = 27)\nOutside scope, database: 15\nWeb and official: 12"),
 bx(7, 12, 62, 8, 30, "Sources included in the synthesis (n = 46)\nPeer-reviewed articles 21; unindexed journal\narticle 1; conference paper 1; thesis 1;\ninstitutional reports and data 10;\nnews, press and company items 12"))
side <- rbind(bx(8, 1, 9, 78, 100, "IDENTIFICATION", "#1F4E79"), bx(9, 1, 9, 34, 76, "SCREENING", "#1F4E79"), bx(10, 1, 9, 8, 32, "INCLUDED", "#1F4E79"))
p <- ggplot() +
 geom_rect(data = b, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax), fill = b$fill, colour = "#1F4E79") +
 geom_text(data = b, aes(x = (xmin + xmax) / 2, y = (ymin + ymax) / 2, label = txt), family = "serif", size = 3.0, lineheight = 1.05) +
 geom_rect(data = side, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax), fill = side$fill, colour = "#1F4E79") +
 geom_text(data = side, aes(x = (xmin + xmax) / 2, y = (ymin + ymax) / 2, label = txt), family = "serif", size = 3.0, angle = 90, colour = "white", fontface = "bold") +
 annotate("segment", x = c(37, 37, 37, 62, 62), xend = c(37, 37, 37, 66, 66), y = c(78, 62, 40, 70, 43), yend = c(76, 54, 30, 70, 43), arrow = arrow(length = unit(2, "mm")), colour = "#1F4E79") +
 annotate("segment", x = 62, xend = 66, y = 90, yend = 90, arrow = arrow(length = unit(2, "mm")), colour = "#1F4E79") +
 annotate("text", x = 55, y = 105, label = "PRISMA-ScR FLOW DIAGRAM", family = "serif", fontface = "bold", size = 4.5) +
 annotate("segment", x = 38, xend = 72, y = 103.2, yend = 103.2) +
 coord_cartesian(xlim = c(0, 100), ylim = c(6, 108), clip = "off") + theme_void()
save_fig(p, "A5_prisma_scr_flow.png", w = 8, h = 6)
