#
# This is the server logic of a Shiny web application. You can run the
# application by clicking 'Run App' above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)
library(dplyr)
library(tidyr)
library(ggplot2)
library(ggpubr)
library(ggridges)
library(pheatmap)
library(viridis)
library(datasets)
library(patchwork)
library(rstatix)
library(pcaMethods)
# library(palmerpenguins)
library(gt)
library(gtsummary)
library(corrplot)


options(shiny.maxRequestSize = 30*1024^2)


# Define server logic required to draw a histogram
function(input, output, session) {
  

    ## Load data
    ##----------
  
    data <- reactive({
      
      # Verify that a file was selected
      req(input$file1)

      # Retrieve the file
      file_load <- input$file1

      # Retrieve filr extension
      ext <- tools::file_ext(file_load$datapath)

      # Verify if it is a good format (CSV)
      validate(need(ext == "csv", "Please upload a CSV file"))


      # Read file
      read.csv(file_load$datapath, header = TRUE, dec = ".",
                       stringsAsFactors = FALSE)
      
    })
    
    
    output$file1_contents <- renderText({
      # print("You must load a CSV file \n ")
      "You must load a CSV file => Col1: Samples names | Col2: Groups | Col3-ncol: numeric values"
    })
    
    
    ## Display data
    output$table <- DT::renderDataTable(DT::datatable({
      
      data()
      
      }))
    

    
    ## Update selectInput with columns names of data loaded
    observeEvent(data(), {
      updateSelectInput(session, "variables",
                        choices = as.list(colnames(data()[,c(3:ncol(data()))])),
                        selected = colnames(data())[3])
    })
    
    
    observeEvent(data(), {
      updateSelectInput(session, "Biological_Factor",
                        choices = as.list(unique(data()[,2])),
                        selected = unique(data()[,2])[1:2])
    })
    
    
    
    

    
    ## Data Exploration
    ##-----------------

    ## Principal Component Analysis
    plot_PCA <- reactive({
      
      set.seed(25365)
      data_df  <- data()[sample(1:nrow(data()), size = nrow(data())), ]
      
      data_num <- data_df[,-c(1:2)]
      
      
      
      ## log transform
      if (input$logarithm == "log2"){
        data_num_log <- log2(data_num + 1)
      }
      
      else if (input$logarithm == "log10"){
        data_num_log <- log10(data_num + 1)
      }
      
      else {
        data_num_log <- data_num
      }
      
      
      ## Scaling
      if (input$scaling == "Unit Variance"){
        data_num_log_scaled <- prep((data_num_log), center = TRUE, scale = "uv")
      }
      
      else if (input$scaling == "Pareto"){
        data_num_log_scaled <- prep((data_num_log), center = TRUE, scale = "pareto")
      }
      
      else {
        data_num_log_scaled <- prep((data_num_log), center = TRUE, scale = "none")
      }


      # PCA 
      pca_res <- prcomp((data_num_log_scaled), scale. = FALSE)
      
      # Variance explained
      var_explained <- (pca_res$sdev^2 / sum(pca_res$sdev^2)) * 100
      # cat("Explained Variance par PC1 :", round(var_explained[1], 1), "%\n")
      # cat("Explained Variance par PC2 :", round(var_explained[2], 1), "%\n")
      
      # Data preparation for ggplot
      pca_df <- data.frame(
        Samples = data_df[,1],
        PC1 = pca_res$x[,1],
        PC2 = pca_res$x[,2],
        Groups = data_df[,2]
      )
      
      
      # Plot PCA
      plot_PCA <- ggplot(pca_df, aes(x = PC1, y = PC2, color = Groups, shape = Groups)) +
        geom_point(size = 3.5) +
        # geom_text(data = pca_df, vjust = -1, size = 5, label = pca_df$Samples) +
        theme_bw(base_rect_size = 1.5) +
        stat_ellipse(
          data = pca_df,
          aes(x = PC1, y = PC2, fill = Groups),
          geom = "polygon",
          alpha = 0.2,
          show.legend = FALSE,
          color = NA
        ) +
        ggtitle("") +
        theme(plot.title = element_text(hjust = 0.5),
              axis.text.x = element_text(size = 12, color = "black"),
              axis.text.y = element_text(size = 12, color = "black"),
              axis.title = element_text(size = 15, color = "black"),
              title = element_text(size = 15),
              legend.text = element_text(size = 12)) + 
        labs(x = paste0("PC1 (", round(var_explained[1], 1), "%)"),
             y = paste0("PC2 (", round(var_explained[2], 1), "%)")) +
        scale_fill_viridis(discrete=TRUE, name="") 
      
      
      plot_PCA
      
      
    })
    
    
    ## display PCA plot
    output$displayPCA <- renderPlot({
      
      plot_PCA()

    })
    
    
    ## Load PCA plot
    
    ### PDF
    output$downloadPCA_pdf <- downloadHandler(
      filename = function () {
        "PCA.pdf"
      },
      content = function(file) {
        
        ggsave(
          filename = file,
          plot = plot_PCA(),
          device = "pdf",
          width = 8,
          height = 6
        )
      }
    )
    
    
    ### PNG
    output$downloadPCA_png <- downloadHandler(
      filename = function () {
        "PCA.png"
      },
      content = function(file) {
        
        ggsave(
          filename = file,
          plot = plot_PCA(),
          device = "png",
          width = 8,
          height = 6
        )
      }
    )
    
    
    
    
    ## Heatmap
    ## Update sliderInput
    observeEvent(data(), {
      updateSliderInput(
        session,
        inputId = "slider_samples",
        min = 1,
        max = nrow(data()),
        value = median(nrow(data()))
      )

    })
    
    ## Update sliderInput
    observeEvent(data(), {
      updateSliderInput(
        session,
        inputId = "slider_var",
        min = 1,
        max = ncol(data()[,-c(1:2)]),
        value = median(ncol(data()[,-c(1:2)]))
      )
      
    })
    
    
    
    pHeat <- reactive({
      
      # # Verifier qu'un fichier was selected
      # req(input$file1)
      # 
      # # Recuperer le fichier
      # file_load <- input$file1
      # 
      # # Recuperer l'extension
      # ext <- tools::file_ext(file_load$datapath)
      # 
      # # Verifier qu'il s'agit d'un CSV
      # validate(need(ext == "csv", "Please upload a csv file"))
      # 
      # # Lire le fichier
      # data <- read.csv(file_load$datapath, header = TRUE, dec = ".",
      #                  stringsAsFactors = FALSE)
      
      # ##Data for heatmap
      # myGroups <- data.frame(Groups = c(data()[,2]))
      # rownames(myGroups) <- data()[,1]
      # myGroups_color <- list(Groups = c(unique(data()[,2])[[1]] = "blue",
      #                                   unique(data()[,2])[[2]] = "deeppink"))
      
      # myGroups_color <- list(Groups = c("U937" = "darkgreen",
      #                                   "MOLM14" = "deeppink",
      #                                   "NSG" = "blue"))

      # print(as.list(unique(myGroups))[[1]])
      
      
      
      dataMatrix <- as.matrix(data()[, -c(1:2)])
      dataMatrix <- dataMatrix[,colSums(dataMatrix) > 0]
      rownames(dataMatrix) <- data()[,1]
      # print(dataMatrix[1:5,1:5])
      

      
      # Plot Heat
      pHeat <- pheatmap::pheatmap(t(dataMatrix[c(1:input$slider_samples),c(1:input$slider_var)]), 
                                  scale = "row",
                                  # annotation_col = myGroups,
                                  # annotation_colors = myGroups_color,
                                  show_rownames = TRUE,
                                  show_colnames = TRUE)
      pHeat
      
     
      
    })
    
    
    
    output$displayHeatmap <- renderPlot({
      
      pHeat()
 
    })
    
    
    
    ## Load Heatmap plot 
    ### PDF
    output$downloadHeatmap_pdf <- downloadHandler(
      filename = function () {
        "Heatmap.pdf"
      },
      content = function(file) {
        
        ggsave(
          filename = file,
          plot = pHeat(),
          device = "pdf",
          width = 8,
          height = 6
        )
      }
    )
    
    
    ### PNG
    output$downloadHeatmap_png <- downloadHandler(
      filename = function () {
        "Heatmap.png"
      },
      content = function(file) {
        
        ggsave(
          filename = file,
          plot = pHeat(),
          device = "png",
          width = 8,
          height = 6
        )
      }
    )
    
    
    
    
    
    
    
    
    ## Data Analysis
    ##--------------
    
    observeEvent(data(), {
      updateSelectInput(session, "variablesStats",
                        choices = as.list(colnames(data()[,c(3:ncol(data()))])),
                        selected = colnames(data())[3])
    })
    
    
    observe({
      if (input$questions == "Compare 2 groups"){
        observeEvent(data(), {
          updateSelectInput(session, "analysis",
                            choices = list("Wilcoxon test", "T-test"),
                            selected = "Wilcoxon test")
        })
      }
      
      else if (input$questions == "Compare more than 2 groups"){
        observeEvent(data(), {
          updateSelectInput(session, "analysis",
                            choices = list("ANOVA","Kruskall Wallis"),
                            selected = "ANOVA")
        })
      }
      
      
      # else if (input$questions == "Proportion"){
      #   observeEvent(data(), {
      #     updateSelectInput(session, "analysis",
      #                       choices = list("Chi-square"),
      #                       selected = "Chi-square")
      #   })
      # }
      
      
    })
    
    

    resultStats <- reactive({
      
      df <- data()[as.vector(data()[,2]) %in% c(input$Biological_Factor), ]
      
      
      features <- colnames(df[, -c(1:2)])
      
      df_long <- df %>%
        pivot_longer(cols = all_of(features), names_to = "Features", values_to = "Expression")
      
       colnames(df_long)[[2]] <- "Groups"
       
      #  print(df_long) 
      
      
      if (input$analysis == "Wilcoxon test"){
        
        df_long_stat_test <- df_long %>%
          group_by(Features) %>%
          wilcox_test(Expression ~ Groups) %>%
          adjust_pvalue(method = "BH") %>%
          add_significance("p.adj") %>%
          select(-.y.)
        
        df_long_stat_test
        
        # print(df_long) 
        
      }
      
      
      
      else if (input$analysis == "T-test"){
        
          df_long_stat_test <- df_long %>%
            group_by(Features) %>%
            t_test(Expression ~ Groups) %>%
            adjust_pvalue(method = "BH") %>%
            add_significance("p.adj") %>%
            select(-.y.)
          
        df_long_stat_test
        
      }
      
      
      else if (input$analysis == "Kruskall Wallis"){
        
        df_long_stat_test <- df_long %>%
          group_by(Features) %>%
          kruskal_test(Expression ~ Groups) %>%
          adjust_pvalue(method = "BH") %>%
          add_significance("p.adj") %>%
          select(-.y.)
        
        df_long_stat_test
        
      }
      
      else if (input$analysis == "ANOVA"){

        df_long_stat_test <- df_long %>%
          group_by(Features) %>%
          anova_test(Expression ~ Groups) %>%
          adjust_pvalue(method = "BH") %>%
          add_significance("p.adj") %>%
          arrange(p.adj)
        
        df_long_stat_test
        
      }
      
      # print(df_long)

      
    })
    
    
    
    
    output$results_stats <- renderTable({
      head(resultStats(), 10)
      
    })
    
    
    output$downloadStats_res <- downloadHandler(
      filename = "Results.csv",
      content = function(file) {
        write.csv(resultStats(), file, row.names = FALSE, dec = ".")
      }
    )
    
    
    
    
    output$message <- renderText({
      
      if (input$analysis == "ANOVA" | input$analysis == "T-test"){
        paste0("To do ", input$analysis, ", your data must meet some assumptions: \n
               Independence of observations,
               Normality of data (see Histogram, Q-Q plot),
               Equality of variances (see levent test result)")
      }
    })
    

    output$histo <- renderPlot({
      
      df <- data()[as.vector(data()[,2]) %in% c(input$Biological_Factor), ]
      
      if (input$analysis == "T-test" | input$analysis == "ANOVA"){
        
        features <- df[,input$variablesStats]
        
        pHisto <- ggplot(df, aes(x = features)) + 
          geom_histogram(fill="#6901a2", color="#e9ecef", alpha=0.9, bins = 30) +
          # geom_density() +
          theme_minimal() +
          ggtitle(input$variablesStats) +
          theme(plot.title = element_text(hjust = 0.5),
                axis.text.x = element_text(size = 12, color = "black"),
                axis.text.y = element_text(size = 12, color = "black"),
                axis.title = element_text(size = 15, color = "black"),
                axis.title.x = element_blank(),
                title = element_text(size = 15),
                legend.text = element_text(size = 12)) + 
          scale_fill_viridis(discrete=TRUE, name="")
        
        
        pHisto
        
      }
       
    })
    
    
    output$histo_anov <- renderPlot({
      
      df <- data()[as.vector(data()[,2]) %in% c(input$Biological_Factor), ]
      
      if (input$analysis == "T-test" | input$analysis == "ANOVA"){
        
        features <- df[,input$variablesStats]
        
        pHisto <- ggplot(df, aes(x = features)) + 
          geom_histogram(fill="#6901a2", color="#e9ecef", alpha=0.9, bins = 30) +
          # geom_density() +
          theme_minimal() +
          ggtitle(input$variablesStats) +
          theme(plot.title = element_text(hjust = 0.5),
                axis.text.x = element_text(size = 12, color = "black"),
                axis.text.y = element_text(size = 12, color = "black"),
                axis.title = element_text(size = 15, color = "black"),
                axis.title.x = element_blank(),
                title = element_text(size = 15),
                legend.text = element_text(size = 12)) + 
          scale_fill_viridis(discrete=TRUE, name="")
        
        
        pHisto
        
      }
      
    })
    
    
    
    
    output$normal <- renderPlot({
      
      if (input$analysis == "T-test" || input$analysis == "ANOVA"){
        qqnorm(data()[,input$variablesStats], pch = 1, frame = FALSE)
        qqline(data()[,input$variablesStats], col = "#3a86d4", lwd = 2)
      }
      
    })
    
    output$normal_anov <- renderPlot({
      
      if (input$analysis == "T-test" || input$analysis == "ANOVA"){
        qqnorm(data()[,input$variablesStats], pch = 1, frame = FALSE)
        qqline(data()[,input$variablesStats], col = "#3a86d4", lwd = 2)
      }
      
    })
    
    
    
    output$resultStats <- renderTable({

      df <- data()[as.vector(data()[,2]) %in% c(input$Biological_Factor), ]

      if (input$analysis == "T-test" | input$analysis == "ANOVA") {

        features <- c(input$variablesStats) ##colnames(data()[, -c(1:2)])

        df_long <- df %>%
          pivot_longer(cols = all_of(features), names_to = "Features", values_to = "Expression")

         colnames(df_long)[[2]] <- "Groups"
        #head(df_long)


        df_long_stat_test <- df_long %>%
          group_by(Features) %>%
          shapiro_test(Expression) %>%
          select(-variable)

        # head(df_long_stat_test,10)
        df_long_stat_test
        
        
        # model <- lm(input$variables ~ SEX, data = data())
        # shapiro_test(residuals(model))

          

      }

    })
    
    
    output$resultStats_anov <- renderTable({
      
      df <- data()[as.vector(data()[,2]) %in% c(input$Biological_Factor), ]
      
      if (input$analysis == "T-test" | input$analysis == "ANOVA") {
        
        features <- c(input$variablesStats) ##colnames(data()[, -c(1:2)])
        
        df_long <- df %>%
          pivot_longer(cols = all_of(features), names_to = "Features", values_to = "Expression")
        
        colnames(df_long)[[2]] <- "Groups"
        #head(df_long)
        
        
        df_long_stat_test <- df_long %>%
          group_by(Features) %>%
          shapiro_test(Expression) %>%
          select(-variable)
        
        # head(df_long_stat_test,10)
        df_long_stat_test
        
        
        # model <- lm(input$variables ~ SEX, data = data())
        # shapiro_test(residuals(model))
        
        
        
      }
      
    })

        
    
    # output$homogeneityVar <- renderPlot({
    # 
    #   df <- data()[as.vector(data()[,2]) %in% c(input$Biological_Factor), ]
    # 
    # 
    #  # features <- #colnames(df[, -c(1:2)])
    # 
    #   df_long <- df #%>%
    #     # pivot_longer(cols = all_of(features), names_to = "Features", values_to = "Expression")
    # 
    #   colnames(df_long)[[2]] <- "Groups"
    # 
    #   df_long$Groups <- as.factor(df_long$Groups)
    #   
    #   print(df_long[,c(input$variablesStats, "Groups")])
    # 
    # 
    # 
    #   if (input$analysis == "T-test" | input$analysis == "ANOVA") {
    # 
    #     model <- aov(input$variablesStats ~ Groups, data = df_long)
    # 
    #     plot(model, 1)
    # 
    #   }
    # 
    #   # head(df_long,5)
    # 
    # 
    # 
    # })

    
    output$resultStats_var <- renderTable({

      if (input$analysis == "T-test" | input$analysis == "ANOVA") {
        features <- c(input$variablesStats) ##colnames(data()[, -c(1:2)])

        df_long <- data() %>%
          pivot_longer(cols = all_of(features), names_to = "Features", values_to = "Expression")

        colnames(df_long)[[2]] <- "Groups"
        #head(df_long)


        df_long_stat_test <- df_long %>%
          group_by(Features) %>%
          levene_test(Expression ~ Groups) #%>%
        # select(-variable)

        # head(df_long_stat_test,10)

      }

    })
    
    
    output$resultStats_var_anov <- renderTable({
      
      if (input$analysis == "T-test" | input$analysis == "ANOVA") {
        features <- c(input$variablesStats) ##colnames(data()[, -c(1:2)])
        
        df_long <- data() %>%
          pivot_longer(cols = all_of(features), names_to = "Features", values_to = "Expression")
        
        colnames(df_long)[[2]] <- "Groups"
        #head(df_long)
        
        
        df_long_stat_test <- df_long %>%
          group_by(Features) %>%
          levene_test(Expression ~ Groups) #%>%
        # select(-variable)
        
        # head(df_long_stat_test,10)
        
      }
      
    })
   
    
    output$resultStats_conclu <- renderText({

      if (input$analysis == "T-test" | input$analysis == "ANOVA"){

        "Shapiro-Wilk test : if p > 0.05, then variable is normally distribued"
      }
      

    })
    
    output$resultStats_conclu_anov <- renderText({
      
      if (input$analysis == "T-test" | input$analysis == "ANOVA"){
        
        "Shapiro-Wilk test : if p > 0.05, then variable is normally distribued"
      }
      
      
    })

    output$resultStats_varConclu <- renderText({

      if (input$analysis == "T-test" | input$analysis == "ANOVA"){

        "Leven test: if p > 0.05, then there is equality of variances"
     }

    })
    
    output$resultStats_varConclu_anov <- renderText({
      
      if (input$analysis == "T-test" | input$analysis == "ANOVA"){
        
        "Leven test: if p > 0.05, then there is equality of variances"
      }
      
    })

    
    
    ## Visualization
    
    pStats_Viz <- reactive({
      
  
      df <- data()
      colnames(df)[[2]] <- "Groups"
      df <- df[df$Groups %in% c(input$Biological_Factor), ]
      
      
      # Groups <- as.vector(data[data$Groups %in% c(input$Biological_Factor), 2])
      Features <- df[,input$variablesStats]
      
      
      
      
      if (input$visualizationStats == "Boxplot") {
        
        my_comparisons <- list( c(df$Groups[[1]], df$Groups[[2]]))
        
        pBoxplot <- ggboxplot(df, x = "Groups", y = input$variablesStats,
                              color = "Groups", #palette =c("#00AFBB", "#E7B800"),
                              add = "jitter",
                              shape = "Groups") + xlab("") +
          stat_compare_means(comparisons = my_comparisons, label = "p.signif") 
        
        
        pBoxplot
        
      }
      
      else if (input$visualizationStats == "Violinplot") {
        
        
        my_comparisons <- list( c(df$Groups[[1]], df$Groups[[2]]))
        
        pViolinplot <- ggviolin(df, x = "Groups", y = input$variablesStats,
                                color = "Groups", fill = "Groups", #palette =c("#00AFBB", "#E7B800"),
                                add = "boxplot", add.params = list(fill = "white"), #add = "jitter",
                                shape = "Groups") +
          stat_compare_means(comparisons = my_comparisons, label = "p.signif")
        
        pViolinplot
        
      }
      
      
    })
    

    output$displayStats <- renderPlot({
      
      pStats_Viz()
      
    })

    
    
    
    ### PDF
    output$downloadStats_res_pdf <- downloadHandler(
      filename = function () {
        "results_plot.pdf"
      },
      content = function(file) {

        ggsave(
          filename = file,
          plot = pStats_Viz(),
          device = "pdf",
          width = 8,
          height = 6
        )
      }
    )


    ### PNG
    output$downloadStats_res_png <- downloadHandler(
      filename = function () {
        "results_plot.png"
      },
      content = function(file) {

        ggsave(
          filename = file,
          plot = pStats_Viz(),
          device = "png",
          width = 8,
          height = 6
        )
      }
    )
    
    
    
    
    
    ## Data Correlation
    ##-----------------
    
    ## Update selectInput with columns names of data loaded
    observeEvent(data(), {
      updateSelectInput(session, "variablesCorr",
                        choices = as.list(colnames(data()[,c(3:ncol(data()))])))
    })



    ## Show data table with columns selected or correlation analysis
    output$data_corr <- renderTable({

      variables_selected <- c(input$variablesCorr)
      dataCorr <- as.matrix(data()[,variables_selected])

      head(dataCorr)


    })


    ## Show correlation plot

    pCorr <- reactive ({

      if (length((input$variablesCorr)) >= 3){

        variables_selected <- c(input$variablesCorr)
        dataCorr <- as.matrix(data()[,variables_selected])

        if (input$typeCorr == "Pearson"){
          corr_val <- cor(dataCorr, use = "pairwise.complete.obs",
                          method = "pearson")

          cor.mtest <- function(mat) {

            mat <- as.matrix(mat)
            n <- ncol(mat)
            p.mat <- matrix(NA, n, n)
            diag(p.mat) <- 0

            for (i in 1:(n - 1)) {
              for (j in (i + 1):n) {

                test <- cor.test(mat[, i], mat[, j],
                                 method = "pearson",
                                 use = "complete.obs")

                p.mat[i, j] <- p.mat[j, i] <- test$p.value
              }
            }

            colnames(p.mat) <- rownames(p.mat) <- colnames(mat)
            p.mat
          }

          p_matrix <- cor.mtest(dataCorr)



          pCorr <- corrplot(corr_val, method = "circle",
            type = "upper", order = "hclust",
            tl.col = "black", tl.srt = 45,

            p.mat = p_matrix,
            sig.level = c(0.001, 0.01, 0.05),
            insig = "label_sig",
            pch.cex = 2.5, pch.col = "black"
          )

          pCorr

        }

        if (input$typeCorr == "Spearman"){
          corr_val <- cor(dataCorr, method = "spearman")

        }


        pCorr <- corrplot(corr_val, type = "upper", order = "hclust",
                          tl.col = "black", tl.srt = 45,
                          col = colorRampPalette(c("#b2182b", "white", "#3a86d4"))(200)
        )

        pCorr
      }

      else if (length((input$variablesCorr)) == 2){

        variables_selected <- c(input$variablesCorr)
        dataCorr <- as.matrix(data()[,variables_selected])

        if (input$typeCorr == "Pearson"){
          corr_val <- cor.test(dataCorr[,1], dataCorr[,2], method = "pearson")

          R <- round(corr_val$estimate, 3)
          pvalue <- round(corr_val$p.value, 3)


        }

        else if (input$typeCorr == "Spearman"){
          corr_val <- cor.test(dataCorr[,1], dataCorr[,2], method = "spearman")

          R <- round(corr_val$estimate, 3)
          pvalue <- round(corr_val$p.value, 3)


        }

        Corr <- input$typeCorr
        pCorr <- ggplot(dataCorr, aes(x = dataCorr[,1], y = dataCorr[,2])) +
          geom_point(color = "blue", size = 2) +
          geom_smooth(method = "lm", color = "red", se = FALSE) +
          annotate("text", x = max(dataCorr[,1]) - 0.02,
                   y = max(dataCorr[,2]) - 0.01,
            label = paste0( "R = ", R, "\nPvalue = ", pvalue),
            hjust = 1, vjust = 1,  size = 6)+
          theme_minimal() +
          theme(plot.title = element_text(hjust = 0.5),
                axis.text.x = element_text(size = 13, color = "black"),
                axis.text.y = element_text(size = 13, color = "black"),
                axis.title = element_text(size = 15, color = "black"),
                title = element_text(size = 15),
                legend.text = element_text(size = 12)) +
          labs(title = paste0(Corr, " Correlation"),
               x = colnames(dataCorr)[[1]], y = colnames(dataCorr)[[2]])


        pCorr

      }


      else {
        print("Choose more than 1 variable !")
      }

    })



    output$displayCorr<- renderPlot({
      pCorr()

    })

    ## Download plot correlation

    ### PDF
    output$downloadCorr_pdf <- downloadHandler(
      filename = function () {
        "Correlation.pdf"
        },
      content = function(file) {

        export_plot(file, "pdf")
        # ggsave(
        #   filename = file,
        #   plot = pCorr(),
        #   device = "pdf",
        #   width = 8,
        #   height = 6
        # )
      }
    )


    ### PNG
    output$downloadCorr_png <- downloadHandler(
      filename = function () {
        "Correlation.png"
      },
      content = function(file) {

        export_plot(file, "png")
        # ggsave(
        #   filename = file,
        #   plot = pCorr(),
        #   device = "png",
        #   width = 8,
        #   height = 6
        # )
      }
    )

    # 
    # 
    # ### PDF
    # output$downloadCorr_pdf_2 <- downloadHandler(
    #   
    #   filename = function() {
    #     "correlation_plot.pdf"
    #   },
    #   
    #   content = function(file) {
    #     
    #     pdf(file, width = 10, height = 8)
    #     
    #     corrplot(corr_val, type = "upper", order = "hclust",
    #              tl.col = "black", tl.srt = 45,
    #              col = colorRampPalette(c("#b2182b", "white", "#3a86d4"))(200)
    #     )
    #     
    #     dev.off()
    #   }
    # )
    # 
    # 
    # 
    # ### PNG
    # output$downloadCorr_png_2 <- downloadHandler(
    #   
    #   filename = function() {
    #     "correlation_plot.png"
    #   },
    #   
    #   content = function(file) {
    #     
    #     png(
    #       file,
    #       width = 3000,
    #       height = 2400,
    #       res = 300
    #     )
    #     
    #     corrplot(corr_val, type = "upper", order = "hclust",
    #              tl.col = "black", tl.srt = 45,
    #              col = colorRampPalette(c("#b2182b", "white", "#3a86d4"))(200)
    #     )
    #     
    #     dev.off()
    #   }
    # )

    

    
    
    
    
    
    ## Data Visualization
    ##-------------------

    ## Plot
    pViz <- reactive({

      df <- data()
      colnames(df)[[2]] <- "Groups"

      # Groups <- df[,2]
      Features <- df[,input$variables]
      
      # print(head(df))
      
      



      # ##Data for heatmap
      # myGroups <- data.frame(Groups = c(data()[,2]))
      # rownames(myGroups) <- data()[,1]
      # myGroups_color <- list(Groups = c("U937" = "darkolivegreen",
      #                                   "MOLM14" = "deeppink",
      #                                   "NSG" = "blue"))
      # 
      #  # print(input$Biological_Factor)
      # 
      # 
      # 
      # 
      # dataMatrix <- as.matrix(data[, -c(1:2)])
      # dataMatrix <- dataMatrix[,colSums(dataMatrix) > 0]
      # rownames(dataMatrix) <- data[,1]
      # # print(dataMatrix[,1:5])


      if (input$visualizations == "Boxplot") {

        # pBoxplot <- ggplot(df, aes(x = Groups, y = Features, fill = Groups)) +
        #   geom_boxplot() +
        #   # facet_grid(. ~ Metabolite) +
        #   scale_fill_viridis(discrete = TRUE, alpha=0.6) +
        #   theme_minimal() +
        #   ggtitle(input$variables) +
        #   theme(plot.title = element_text(hjust = 0.5),
        #         axis.text.x = element_text(size = 12, color = "black"),
        #         axis.text.y = element_text(size = 12, color = "black"),
        #         axis.title = element_text(size = 15, color = "black"),
        #         title = element_text(size = 15),
        #         legend.text = element_text(size = 12)) # +
        # 
        #   # # ylab()
        # 
        # pBoxplot
        
        my_comparisons <- list( c(df$Groups[[1]], df$Groups[[2]]))

        pBoxplot <- ggboxplot(df, x = "Groups", y = input$variables,
                              color = "Groups", #palette =c("#00AFBB", "#E7B800"),
                              add = "jitter",
                              shape = "Groups") + xlab("") +
          stat_compare_means(comparisons = my_comparisons, label = "p.signif")


        pBoxplot


      }

      else if (input$visualizations == "Violinplot") {
      # 
      #   pViolinplot <- ggplot(data, aes(x = Groups, y = Metabolite, fill = Groups)) +
      #     geom_violin(width=1.4) +
      #     geom_boxplot(width=0.1, color="black", alpha=0.7) +
      # 
      #     scale_fill_viridis(discrete = TRUE, alpha=0.6) +
      #     geom_jitter(color="black", size=0.4, alpha=0.9) +
      #     theme_minimal() +
      #     # ylab(input$variables) +
      #     ggtitle(input$variables) +
      #     theme(plot.title = element_text(hjust = 0.5),
      #           axis.text.x = element_text(size = 12, color = "black"),
      #           axis.text.y =element_text(size = 12, color = "black"),
      #           axis.title = element_blank(), ##element_text(size = 15, color = "black"),
      #           title = element_text(size = 15),
      #           legend.text = element_text(size = 12)) +
      #     # labs(x = paste0("PC1 (", round(var_explained[1], 1), "%)"),
      #     #      y = paste0("PC2 (", round(var_explained[2], 1), "%)")) +
      #     scale_fill_viridis(discrete=TRUE, name="")
      # 
      #   pViolinplot
      
            my_comparisons <- list( c(df$Groups[[1]], df$Groups[[2]]))
            
            pViolinplot <- ggviolin(df, x = "Groups", y = input$variables,
                                    color = "Groups", fill = "Groups", 
                                    #palette =c("#00AFBB", "#E7B800"),
                                  add = "boxplot", add.params = list(fill = "white"),
                                  shape = "Groups") + xlab("") +
              stat_compare_means(comparisons = my_comparisons, label = "p.signif")
            
            
            pViolinplot
      
  }


      else if (input$visualizations == "RidgePlot"){

        ggplot(df, aes(x = input$variables, y = Groups, fill = Groups)) +
          geom_density_ridges() +
          theme_ridges() +
          theme(legend.position = "none") +
          ggtitle("") +
          theme(plot.title = element_text(hjust = 0.5),
                axis.text.x = element_text(size = 14, color = "black"),
                axis.text.y = element_text(size = 14, color = "black"),
                axis.title = element_text(size = 15, color = "black"),
                title = element_text(size = 15),
                legend.text = element_text(size = 12)) +
          xlab("") +
          ylab("") +
          scale_fill_viridis(discrete=TRUE, name="")
      }
      

      # else if (input$visualizations == "PieChart"){
      # 
      #   # Basic piechart
      #   ggplot(data, aes(x="", y=Metabolite, fill=Groups)) +
      #     geom_bar(stat="identity", width=1, color="white") +
      #     coord_polar("y", start=0) +
      # 
      #     theme_void() + # remove background, grid, numeric labels
      #     ggtitle(input$variables) +
      #     theme(plot.title = element_text(hjust = 0.5),
      #           axis.text.x = element_text(size = 12, color = "black"),
      #           axis.text.y = element_text(size = 12, color = "black"),
      #           axis.title = element_text(size = 15, color = "black"),
      #           title = element_text(size = 15),
      #           legend.text = element_text(size = 12)) +
      #     # labs(x = paste0("PC1 (", round(var_explained[1], 1), "%)"),
      #     #      y = paste0("PC2 (", round(var_explained[2], 1), "%)")) +
      #     scale_fill_viridis(discrete=TRUE, name="")
      # }


      else if (input$visualizations == "Histogram") {

        pHistogram <- ggplot(df, aes(x= Features)) +
          geom_histogram(fill="#43c2c2", color="#e9ecef", alpha=0.9, bins = 30) +
          theme_minimal() +
          ggtitle(input$variables) +
          theme(plot.title = element_text(hjust = 0.5),
                axis.text.x = element_text(size = 14, color = "black"),
                axis.text.y = element_text(size = 14, color = "black"),
                axis.title = element_text(size = 15, color = "black"),
                title = element_text(size = 15),
                legend.text = element_text(size = 12)) +
          xlab("") +
          scale_fill_viridis(discrete=TRUE, name="")


        pHistogram

      }

      else if (input$visualizations == "Barplot") {
        pBarplot <- ggplot(df, aes(x = Groups, fill = Groups)) +
          geom_bar() + #color= c("blue", "deeppink", "green")
          theme_minimal() +
          ggtitle("") +
          theme(plot.title = element_text(hjust = 0.5),
                axis.text.x = element_text(size = 14, color = "black"),
                axis.text.y = element_text(size = 14, color = "black"),
                axis.title = element_text(size = 15, color = "black"),
                title = element_text(size = 15),
                legend.text = element_text(size = 12)) +
          scale_fill_viridis(discrete=TRUE, name="") + 
          xlab("")
        
        
        pBarplot

      }



      # else if (input$visualizations == "Heatmap"){
      # 
      #   pHeat <- pheatmap::pheatmap(dataMatrix, scale = "column",
      #                               annotation_row = myGroups,
      #                               annotation_colors = myGroups_color,
      #                               show_rownames = TRUE,
      #                               show_colnames = TRUE)
      #   pHeat
      # 
      # }



    })
    
    
     
    output$displayPlot <- renderPlot({

      pViz()

    })
    
    
    output$tableSummay <- renderTable({
      
      df <- data()
      colnames(df)[[2]] <- "Groups"
      
      df %>%
        group_by(Groups) %>%
        get_summary_stats(input$variables, type = "mean_sd")
 
      
    })
    




    ### PDF
    output$downloadViz_pdf <- downloadHandler(
      filename = function () {
        "plot.pdf"
      },
      content = function(file) {

        ggsave(
          filename = file,
          plot = pViz(),
          device = "pdf",
          width = 8,
          height = 6
        )
      }
    )


    ### PNG
    output$downloadViz_png <- downloadHandler(
      filename = function () {
        "plot.png"
      },
      content = function(file) {

        ggsave(
          filename = file,
          plot = pViz(),
          device = "png",
          width = 8,
          height = 6
        )
      }
    )

    

}
