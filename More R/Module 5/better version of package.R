#' Box hist constructor using S3 OOP
#'
#' @param df  a data frame
#' @param ... extra arguments
#' @importFrom dplyr  relocate where select summarise mutate
#' @importFrom ggplot2 ggplot aes geom_boxplot xlab scale_x_continuous theme geom_histogram
#' @importFrom graphics boxplot
#' @importFrom magrittr %>%
#' @importFrom rlang .data
#'
#' @return a named list of objects
#' @export
#'
#' @examples
#' \dontrun{boxhist(df = ddt)}
boxhist <- function(df,...){ # ... matches histogram args
 . <- df_num <- inout <- NULL

  stopifnot(is.data.frame(df)) # check on data frame

  df_num <- df %>% # create sorted numeric df
    select(where(is.numeric)) %>%
    relocate(sort(colnames(.))) # "." takes the piped data

  df_char <- df %>% # create sorted factor df
    select(where(is.factor)) %>%
    relocate(sort(colnames(.)))

  n_num <- dim(df_num)[2] # number of numerical variables
  n_char <- dim(df_char)[2] # number of categorical variables

  boxl <- vector("list",length = n_num) # Empty lists for boxplot out
  boxhl <- vector("list", length = n_char) # ditto for ggplot objects
  zl <- vector("list", length = n_num) # ditto for variable extreme values

  i <- 1 # initial index
  for(var in names(df_num)){#
    pbase <- df_num %>%
      ggplot(aes(x = .data[[var]])) # tidy eval fix (see ggplot2 help in  R doc)

    pbox <- pbase +
      geom_boxplot(outlier.color = "blue",
                   fill = "green") +
      xlab("")

    bx15 <- boxplot(df_num[var], # all stats from function
                    range = 1.5,
                    plot = FALSE)
    bx3 <- boxplot(df_num[var],
                   range = 3,
                   plot = FALSE)

    boxout15 <- bx15$out
    boxout3 <- bx3$out

    lout <- list(boxout15,boxout3)
    boxl[[i]] <- lout

    pbase2 <- df_num %>%
      mutate(inout = ifelse(is.element(.data[[var]],boxout15), "out",
                            ifelse(.data[[var]] > bx15$stats[2,1] & .data[[var]] < bx15$stats[4,1], "iqr", "in"))) %>%
      ggplot(aes(x = .data[[var]]))

    minmax <- df_num %>% summarise(min = min(.data[[var]]), max = max(.data[[var]]))

    phist <- pbase2 +
      geom_histogram(aes(fill = inout)) +
      theme(legend.position = "top",
            legend.direction = "horizontal") +
      scale_x_continuous(limits = c(minmax$min,minmax$max), oob = scales::squish)




    l <- list(pbox,phist)# will plot two at a time

    boxhl[[i]] <- l



    z <- scale(df_num[var])
    zl[[i]] <- df_num[var][abs(z) >= 2]



    i <- i + 1
  }

  message(paste0("Number of quantitative variables = ", n_num),
          appendLF = TRUE)
  message(paste0("Number of qualitative  variables = ", n_char),
          appendLF = TRUE)

  l <- structure(list(plots = boxhl,
                 taildata = boxl,
                 possibleout = zl,
                 n_char = n_char,
                 n_num = n_num,
                 df_num = df_num,
                 df_char = df_char,
                 data = df),
            class = "boxhist")
  invisible(l)
}



#' Print method for boxhist class
#'
#' @param x an object created from the boxhist constructor
#' @param ... which option takes 1 or 2
#'
#'
#' @return invisible list of plot objects and related objects
#' @export
#'
#' @examples
#' \dontrun{print(ddt, which = 1)}
print.boxhist <- function(x, ...){
  stopifnot(... > 0 & ... <= x$n_num)
  patchwork::wrap_plots(x$plots[[...]],
                        ncol = 1,
                        nrow = 2)

}


#' @title Plot method for class boxhist
#'
#' @param x boxhist object
#' @param ... extra option which = 1, which = 2
#'
#' @return Plots
#' @importFrom graphics barplot
#' @importFrom grDevices rgb
#' @export
#'
#' @examples
#' \dontrun{plot(obj, which = 1)}
plot.boxhist <- function(x, ...){
  which <- NULL
  stopifnot(... > 0 & ... <= x$n_char)
  stopifnot(is.factor(x$df_char[,1]))
  nms <- names(x$df_char)
  tabexp <- substitute(x$df_char[,which], list(...) )
  vchar <- eval(tabexp)
  tab <- table(vchar)
  p <- tab/max(tab)
  barplot(tab,
          col =rgb(0,0,p),
          ylim = c(0, max(tab)),
          main = nms[...])

}



#' @title Summary method for class boxhist
#'
#' @param object object of class boxhist
#' @param ... extra options which = 1 etc
#'
#' @return vector
#' @export
#'
#' @examples
#' \dontrun{summary(object = obj, which = 1)}
summary.boxhist <- function(object, ...){
  stopifnot(... > 0 & ... <= object$n_num)
  object$possibleout[[...]]
}








