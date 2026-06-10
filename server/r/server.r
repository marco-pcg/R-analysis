    install.packages("plumber")
    install.packages("ggplot2")
    library(plumber)
    library(ggplot2)

    #* @filter cors
    function(res) {
    res$setHeader("Access-Control-Allow-Origin", "*")
    plumber::forward()
    }

    #* Return a dynamically generated statistical plot
    #* @param mean The mean of the distribution (default 0)
    #* @param sd The standard deviation (default 1)
    #* @serializer png
    #* @get /plot
    function(mean = 0, sd = 1) {
    mean_val <- as.numeric(mean)
    sd_val <- as.numeric(sd)
    
    # Generate a normal curve based on parameters
    x_vals <- seq(mean_val - 4*sd_val, mean_val + 4*sd_val, length.out = 500)
    df <- data.frame(x = x_vals, y = dnorm(x_vals, mean = mean_val, sd = sd_val))
    
    p <- ggplot(df, aes(x = x, y = y)) +
        geom_line(color = "darkblue", size = 1) +
        labs(title = paste("Normal Distribution (Mean =", mean_val, ", SD =", sd_val, ")"),
            x = "Value", y = "Density") +
        theme_minimal()
    
    print(p) # Plumber captures this printed graphic and serializes it to PNG
    }

    # To run this server in RStudio:
    pr <- pr("server.R")
    pr$run(port = 8000)