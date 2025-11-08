# -------------------------------------------------
# app.R  – 10-Tab Shiny App for Palmer Penguins
# -------------------------------------------------
library(shiny)
library(palmerpenguins)
library(ggplot2)
library(dplyr)
library(tidyr)
library(DT)
library(plotly)
library(ggfortify)
library(reshape2)

# Data prep -------------------------------------------------
penguins <- penguins %>% drop_na()   # remove 2 rows with missing sex

# UI -------------------------------------------------
ui <- fluidPage(
  titlePanel("Palmer Penguins – 10 Stories in 10 Tabs"),
  tags$hr(),
  tabsetPanel(
    # ------------------- Tab 1 -------------------
    tabPanel("1. Meet the Penguins",
             plotOutput("tab1_plot"),
             tags$p(tags$strong("Story:"), 
                    "Three penguin species live on three islands in the Palmer Archipelago. ",
                    "Adélie is the most numerous, followed by Gentoo and Chinstrap. ",
                    "Torgersen Island hosts only Adélie penguins. This bar chart introduces ",
                    "the basic demographic structure of the dataset.")
    ),
    # ------------------- Tab 2 -------------------
    tabPanel("2. Body Mass Distribution",
             plotOutput("tab2_plot"),
             tags$p(tags$strong("Story:"), 
                    "Body mass follows a roughly normal distribution overall, but each species ",
                    "has a distinct peak: Gentoo penguins are the heaviest (mean ~5 kg), ",
                    "Chinstrap are intermediate, and Adélie the lightest. The overlaid density ",
                    "curves highlight these species-specific modes.")
    ),
    # ------------------- Tab 3 -------------------
    tabPanel("3. Flipper Length vs Body Mass",
             plotOutput("tab3_plot"),
             tags$p(tags$strong("Story:"), 
                    "A strong positive linear relationship exists between flipper length and body mass ",
                    "(r ≈ 0.87). A loess smoother shows the trend is consistent across the range, ",
                    "demonstrating that larger flippers are a reliable proxy for overall size.")
    ),
    # ------------------- Tab 4 -------------------
    tabPanel("4. Bill Dimensions",
             plotOutput("tab4_plot"),
             tags$p(tags$strong("Story:"), 
                    "Bill length and depth separate the species almost perfectly. ",
                    "Gentoo have long, shallow bills; Chinstrap have short, deep bills; ",
                    "Adélie sit in between. 95 % confidence ellipses illustrate non-overlapping clusters.")
    ),
    # ------------------- Tab 5 -------------------
    tabPanel("5. Sex Differences",
             plotOutput("tab5_plot"),
             tags$p(tags$strong("Story:"), 
                    "Males are consistently larger than females in every morphometric trait. ",
                    "Boxplots reveal minimal overlap for body mass and flipper length, ",
                    "underscoring sexual dimorphism in penguins.")
    ),
    # ------------------- Tab 6 -------------------
    tabPanel("6. Island Impact",
             plotOutput("tab6_plot"),
             tags$p(tags$strong("Story:"), 
                    "Island environment influences body size. Dream Island hosts the largest Gentoo, ",
                    "while Biscoe Island shows a wider spread of Adélie sizes. ",
                    "Violin plots with jittered points expose fine-grained variation.")
    ),
    # ------------------- Tab 7 -------------------
    tabPanel("7. Yearly Trends",
             plotOutput("tab7_plot"),
             tags$p(tags$strong("Story:"), 
                    "Data were collected over three field seasons (2007-2009). ",
                    "Small multiples of body mass show no dramatic year-to-year shift, ",
                    "but Gentoo mass appears slightly higher in 2008 – possibly a sampling artifact.")
    ),
    # ------------------- Tab 8 -------------------
    tabPanel("8. Correlation Heatmap",
             plotOutput("tab8_plot"),
             tags$p(tags$strong("Story:"), 
                    "All four morphometric variables are highly inter-correlated (r > 0.7). ",
                    "The heatmap uses a diverging palette to instantly convey strength and direction.")
    ),
    # ------------------- Tab 9 -------------------
    tabPanel("9. PCA Biplot",
             plotOutput("tab9_plot"),
             tags$p(tags$strong("Story:"), 
                    "Principal Component Analysis reduces the four measurements to two axes. ",
                    "PC1 (size) explains 87 % of variance; PC2 separates bill shape. ",
                    "Species form tight, non-overlapping clusters.")
    ),
    # ------------------- Tab 10 -------------------
    tabPanel("10. Interactive Explorer",
             fluidRow(
               column(6, DT::dataTableOutput("penguin_table")),
               column(6, plotlyOutput("interactive_plot"))
             ),
             tags$p(tags$strong("Story:"), 
                    "Click rows in the table to highlight corresponding points in the scatter plot. ",
                    "This interactive linkage lets users explore individual penguins and discover outliers.")
    )
  )
)

# SERVER -------------------------------------------------
server <- function(input, output, session) {
  
  # Tab 1
  output$tab1_plot <- renderPlot({
    ggplot(penguins, aes(x = species, fill = island)) +
      geom_bar(position = "dodge") +
      facet_wrap(~ sex, scales = "free_y") +
      labs(title = "Penguin Counts by Species, Island, and Sex",
           x = "Species", y = "Count") +
      theme_minimal(base_size = 14)
  })
  
  # Tab 2
  output$tab2_plot <- renderPlot({
    ggplot(penguins, aes(x = body_mass_g, fill = species)) +
      geom_histogram(aes(y = ..density..), alpha = 0.5, bins = 30, position = "identity") +
      geom_density(alpha = 0.3) +
      labs(title = "Body Mass Distribution by Species",
           x = "Body Mass (g)", y = "Density") +
      theme_minimal(base_size = 14)
  })
  
  # Tab 3
  output$tab3_plot <- renderPlot({
    ggplot(penguins, aes(x = flipper_length_mm, y = body_mass_g, color = species)) +
      geom_point(size = 2, alpha = 0.7) +
      geom_smooth(method = "loess", se = FALSE) +
      labs(title = "Flipper Length vs Body Mass",
           x = "Flipper Length (mm)", y = "Body Mass (g)") +
      theme_minimal(base_size = 14)
  })
  
  # Tab 4
  output$tab4_plot <- renderPlot({
    ggplot(penguins, aes(x = bill_length_mm, y = bill_depth_mm, color = species)) +
      geom_point(size = 2, alpha = 0.8) +
      stat_ellipse(level = 0.95, linetype = "dashed") +
      labs(title = "Bill Length vs Bill Depth",
           x = "Bill Length (mm)", y = "Bill Depth (mm)") +
      theme_minimal(base_size = 14)
  })
  
  # Tab 5
  output$tab5_plot <- renderPlot({
    penguins %>%
      pivot_longer(cols = c(body_mass_g, flipper_length_mm, bill_length_mm, bill_depth_mm),
                   names_to = "Measurement", values_to = "Value") %>%
      ggplot(aes(x = sex, y = Value, fill = sex)) +
      geom_boxplot() +
      facet_wrap(~ Measurement, scales = "free_y") +
      labs(title = "Sex Differences Across Morphometrics") +
      theme_minimal(base_size = 14)
  })
  
  # Tab 6
  output$tab6_plot <- renderPlot({
    ggplot(penguins, aes(x = island, y = body_mass_g, fill = species)) +
      geom_violin(alpha = 0.6) +
      geom_jitter(width = 0.2, alpha = 0.5, size = 1.5) +
      labs(title = "Body Mass by Island and Species",
           x = "Island", y = "Body Mass (g)") +
      theme_minimal(base_size = 14)
  })
  
  # Tab 7
  output$tab7_plot <- renderPlot({
    penguins %>%
      group_by(year, species) %>%
      summarise(mean_mass = mean(body_mass_g), .groups = "drop") %>%
      ggplot(aes(x = factor(year), y = mean_mass, color = species, group = species)) +
      geom_line(size = 1.2) +
      geom_point(size = 3) +
      facet_wrap(~ species, scales = "free_y") +
      labs(title = "Mean Body Mass Across Years",
           x = "Year", y = "Mean Body Mass (g)") +
      theme_minimal(base_size = 14)
  })
  
  # Tab 8
  output$tab8_plot <- renderPlot({
    cor_mat <- penguins %>%
      select(where(is.numeric)) %>%
      cor() %>%
      round(2)
    cor_mat[lower.tri(cor_mat)] <- NA
    melted <- melt(cor_mat, na.rm = TRUE)
    
    ggplot(melted, aes(Var1, Var2, fill = value)) +
      geom_tile(color = "white") +
      geom_text(aes(label = value), color = "black", size = 5) +
      scale_fill_gradient2(low = "blue", high = "red", mid = "white", midpoint = 0) +
      labs(title = "Correlation Heatmap of Numeric Traits") +
      theme_minimal(base_size = 14) +
      theme(axis.title = element_blank())
  })
  
  # Tab 9
  output$tab9_plot <- renderPlot({
    pca_res <- prcomp(penguins[,3:6], scale. = TRUE)
    autoplot(pca_res, data = penguins, colour = 'species',
             loadings = TRUE, loadings.label = TRUE, loadings.colour = 'black',
             loadings.label.size = 4) +
      labs(title = "PCA Biplot of Morphometric Variables") +
      theme_minimal(base_size = 14)
  })
  
  # Tab 10 – Interactive
  output$penguin_table <- DT::renderDataTable({
    datatable(penguins, selection = "single", options = list(pageLength = 10))
  })
  
  output$interactive_plot <- renderPlotly({
    s <- input$penguin_table_rows_selected
    p <- ggplot(penguins, aes(x = flipper_length_mm, y = body_mass_g, color = species)) +
      geom_point(size = 2, alpha = 0.7) +
      theme_minimal(base_size = 12)
    if (length(s)) {
      p <- p + geom_point(data = penguins[s, , drop = FALSE], size = 5, shape = 1, stroke = 2)
    }
    ggplotly(p)
  })
}

# RUN -------------------------------------------------
shinyApp(ui = ui, server = server)




################# Presentation Graphs ####################

library(palmerpenguins); library(ggplot2); library(ggrepel)
ggplot(penguins, aes(flipper_length_mm, body_mass_g, color=species, shape=species)) +
  geom_point(size=3, alpha=0.8) +
  geom_text_repel(data = subset(penguins, body_mass_g > 5500 | flipper_length_mm < 185),
                  aes(label = paste(species, sex)), size=3, show.legend = FALSE) +
  scale_color_manual(values=c("#FF6F00","#1A9641","#D32F2F")) +
  labs(title=NULL, x="Flipper Length (mm)", y="Body Mass (g)") +
  theme_minimal(base_size=14) + theme(legend.position="none")

ggplot(penguins, aes(bill_length_mm, bill_depth_mm, color=species)) +
  geom_point(size=2.5, alpha=0.7) +
  facet_wrap(~species, scales="free") +
  scale_color_manual(values=c("#FF6F00","#1A9641","#D32F2F")) +
  labs(x="Bill Length (mm)", y="Bill Depth (mm)") +
  theme_minimal(base_size=13) +
  theme(strip.text = element_text(face="bold"), legend.position="none")

library(dplyr); library(tidyr)
penguins %>% drop_na() %>%
  ggplot(aes(species, bill_length_mm, fill=sex)) +
  geom_boxplot(alpha=0.8, outlier.alpha=0) +
  geom_jitter(aes(color=sex), width=0.2, size=1.5, alpha=0.6) +
  scale_fill_manual(values=c("#E69F00","#56B4E9")) +
  scale_color_manual(values=c("#E69F00","#56B4E9")) +
  labs(y="Bill Length (mm)", x=NULL) +
  theme_minimal(base_size=14) + theme(legend.position="top")

ggplot(penguins, aes(island, body_mass_g, fill=island)) +
  geom_violin(alpha=0.7) + 
  stat_summary(fun=median, geom="point", size=4, color="white") +
  facet_grid(.~species) +
  scale_fill_manual(values=c("#8DD3C7","#FFFFB3","#BEBADA")) +
  labs(y="Body Mass (g)", x=NULL) +
  theme_minimal(base_size=13) + theme(legend.position="none")

library(plotly)
p <- ggplot(penguins, aes(flipper_length_mm, body_mass_g, color=species, shape=island)) +
  geom_point(size=3, alpha=0.8) + theme_minimal()
ggplotly(p) # Take screenshot of static version for slide

