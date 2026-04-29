# ==============================================================================
# DATA VISUALISATION PORTFOLIO - KTU, THUSO SEHLOHO
# Dataset: Central Bank of Ireland - Payment Statistics Quarterly
# Objective: Analyse the shift from traditional to digital payments
# ==============================================================================

# 1. Load Libraries
library(dplyr)
library(ggplot2)
library(readr)
library(scales)
library(tidyr)

# 2. Data Import
cat("Loading dataset...\n")
pay_data <- read_csv("Master Data.csv")

# 3. Data Wrangling (Tidy Format)
clean_data <- pay_data %>%
  filter(`Counterpart Area` == "Domestic", 
         `Unit Measure` == "PN", 
         RMT_INTTN == "All") %>%
  filter(`Dataset Code` %in% c("QPAY", "QPCP", "QPEM")) %>%
  mutate(Payment_Type = case_when(
    `Dataset Code` == "QPAY" ~ "Cheques",
    `Dataset Code` == "QPCP" ~ "Card Payments",
    `Dataset Code` == "QPEM" ~ "E-Money"
  )) %>%
  mutate(Volume_Millions = as.numeric(`Observation Transmitted`)) %>%
  select(Quarter, Payment_Type, Volume_Millions) %>%
  drop_na()

# Ensure correct chronological order
clean_data$Quarter <- factor(clean_data$Quarter, levels = unique(clean_data$Quarter))

# ==============================================================================
# DYNAMIC KEY DATA POINTS
# ==============================================================================
peak_card <- clean_data %>%
  filter(Payment_Type == "Card Payments") %>%
  slice_max(Volume_Millions, n = 1)

peak_emoney <- clean_data %>%
  filter(Payment_Type == "E-Money") %>%
  slice_max(Volume_Millions, n = 1)

# ==============================================================================
# VISUALISATION 1: LINE CHART 
# ==============================================================================
cat("Generating Line Chart...\n")

line_chart <- ggplot(clean_data, aes(x = Quarter, y = Volume_Millions,
                                     group = Payment_Type,
                                     color = Payment_Type,
                                     linetype = Payment_Type)) +
  
  # Lines & Points
  geom_line(linewidth = 0.9) +
  geom_point(size = 2.3, shape = 21, fill = "white", stroke = 1.1) +
  
  # -------------------------------
# CARD PEAK (Dynamic)
# -------------------------------
geom_point(data = peak_card,
           aes(x = Quarter, y = Volume_Millions),
           color = "#005b96", size = 3) +
  
  annotate("text",
           x = peak_card$Quarter,
           y = peak_card$Volume_Millions * 1.8,
           label = "Peak digital spending\n(Q4 seasonal effect)",
           color = "#005b96", fontface = "italic", size = 3.5) +
  
  annotate("curve",
           x = peak_card$Quarter,
           y = peak_card$Volume_Millions * 1.6,
           xend = peak_card$Quarter,
           yend = peak_card$Volume_Millions,
           curvature = -0.25,
           arrow = arrow(length = unit(0.2, "cm")),
           color = "#005b96") +
  
  # -------------------------------
# E-MONEY PEAK (Dynamic)
# -------------------------------
geom_point(data = peak_emoney,
           aes(x = Quarter, y = Volume_Millions),
           color = "#d64161", size = 3) +
  
  annotate("text",
           x = peak_emoney$Quarter,
           y = peak_emoney$Volume_Millions * 1.8,
           label = "Early peak followed\nby stabilization",
           color = "#d64161", fontface = "italic", size = 3) +
  
  annotate("curve",
           x = peak_emoney$Quarter,
           y = peak_emoney$Volume_Millions * 1.5,
           xend = peak_emoney$Quarter,
           yend = peak_emoney$Volume_Millions,
           curvature = 0.3,
           arrow = arrow(length = unit(0.15, "cm")),
           color = "#d64161",
           alpha = 0.7) +
  
  # -------------------------------
# Takeaway Annotation
# -------------------------------
annotate("text",
         x = levels(clean_data$Quarter)[round(length(levels(clean_data$Quarter))/2)],
         y = min(clean_data$Volume_Millions),
         label = "Cards ↑ steadily | E-money stabilizes | Cheques ↓",
         size = 3.2) +
  
  # Colours & Styles
  scale_color_manual(values = c(
    "Card Payments" = "#005b96",
    "E-Money" = "#d64161",
    "Cheques" = "#7f8c8d"
  )) +
  
  scale_linetype_manual(values = c(
    "Card Payments" = "solid",
    "E-Money" = "solid",
    "Cheques" = "dashed"
  )) +
  
  # Log Scale
  scale_y_log10(
    breaks = c(10, 100, 1000, 10000),
    labels = comma_format()
  ) +
  
  # Reduce clutter
  scale_x_discrete(breaks = function(x) x[seq(1, length(x), by = 2)]) +
  
  # Labels
  labs(
    title = "The Digital Shift: Domestic Payment Volumes in Ireland",
    subtitle = "Relative change across payment methods (log scale for comparability)",
    x = "Financial Quarter",
    y = "Transaction Volume (Millions, Log Scale)",
    color = "Payment Method",
    linetype = "Payment Method",
    caption = "Data Source: Central Bank of Ireland"
  ) +
  
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    legend.position = "top",
    axis.text.x = element_text(angle = 30, hjust = 1, face = "bold"),
    panel.grid.minor = element_blank()
  )

print(line_chart)

ggsave("Chart_1_Final.png", plot = line_chart, width = 10, height = 6, dpi = 300, bg = "white")


# ==============================================================================
# VISUALISATION 2: BOXPLOT (UNCHANGED – ALREADY STRONG)
# ==============================================================================
cat("Generating Boxplot...\n")

clean_data$Payment_Type <- reorder(clean_data$Payment_Type, 
                                   clean_data$Volume_Millions, 
                                   FUN = median)

box_plot <- ggplot(clean_data, aes(x = Payment_Type, y = Volume_Millions, fill = Payment_Type)) +
  geom_boxplot(width = 0.5, alpha = 0.8, color = "black",
               outlier.size = 3, outlier.colour = "red") +
  
  scale_fill_manual(values = c(
    "Cheques" = "#7f8c8d",
    "E-Money" = "#d64161",
    "Card Payments" = "#005b96"
  )) +
  
  scale_y_continuous(labels = comma_format()) +
  
  labs(
    title = "Distribution of Domestic Payment Volumes (2022–2024)",
    subtitle = "Median, spread (IQR), and variability across payment methods",
    x = "Payment Method (Sorted by Median)",
    y = "Transaction Volume (Millions)",
    caption = "Data Source: Central Bank of Ireland"
  ) +
  
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", size = 15),
    axis.title.x = element_text(face = "bold"),
    axis.title.y = element_text(face = "bold"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )

print(box_plot)

ggsave("Chart_2_Boxplot.png", plot = box_plot, width = 8, height = 6, dpi = 300, bg = "white")

cat("Charts Saved.\n")