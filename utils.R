# add options('box.path' = "C:/path/to/parent/") to ~/.Rprofile and
# call this file with: box::use(box_modules/utils)

prop_miss <- function(x,na.rm = TRUE) {
  box::use(r/core[...])  
  mean(is.na(x))
}


create_codebook <- function(.df,stats = list(mean=mean,sd=sd,min=min,max=max,
                                             prop_miss=prop_miss)) {
  
  # takes a dataframe, and outputs a dataframe with variable names, labels
  # and some summ stats
  # useful to get a first sense of a data set.

  # import packages
  box::use(r/core[...])  
  box::use(dplyr[`%>%`, coalesce, mutate, bind_cols ])
  box::use(tibble[tibble, as_tibble_row])
  box::use(purrr[map, map_chr, map_dbl, list_rbind])
  
  labels <- tibble(var = colnames(.df),
                   label = map_chr(.df,function(x) coalesce(attributes(x)$label,"")),
                   type = map_chr(.df, typeof))
  
  

  
  stats_to_tibble <- function(var,stats) {
    map_dbl(stats,~ifelse(is.numeric(var),.x(var,na.rm = TRUE),NA)) %>%
      as_tibble_row()
  }
  
  sumstats <-
    .df %>%
    map(~stats_to_tibble(.x,stats)) %>%
    list_rbind() %>%
    mutate(across(where(is.numeric),
                  ~round(.x,2)))  
  
  bind_cols(labels,sumstats)
}



winsorize <- function(x, lower = 0.05, upper = 0.95){
  box::use(r/core[...]) 
  box::use(dplyr[case_when]) 
  
  # remove outliers
  # I didn't want to include a whole library just for this.
  
  lower_bound <- quantile(x, lower, na.rm = TRUE)  # 5th percentile
  upper_bound <- quantile(x, upper, na.rm = TRUE)  # 95th percentile
  
  #Winsorize: Replace values outside the bounds with the respective bounds
  case_when(
    x < lower_bound ~ lower_bound,
    x > upper_bound ~ upper_bound,
    TRUE ~ x
  )
}





count_label <- function(vector, prefix = "\nn=", suffix = "") {

#  takes a factor or string vector
# outputs same vector, as a factor, with counts appended after a line break
# "category 1" -> "category1\nn=1"  
# useful for plotting

  # import packages
  box::use(dplyr[...])
  box::use(forcats[fct_recode])
  
  
  
  #takes a vector of strings or factor, 
  # output a factor vector with N = N included in the labels
  fct_recode(factor(vector), 
             !!!vector %>%
               as_tibble %>%
               group_by(value) %>%
               summarize(n = n()) %>%
               mutate(value = as.character(value),
                      newlabel = paste0(value,prefix,n, suffix)) %>%
               pull(value, name = newlabel))
  
}


truncate_sample <- function(x, min = NULL, max = NULL, group = 1) {
    # replace high and/or low values by resampling from existing distribution

    # takes four vectors:
    # x - values to truncate
    # min (optional) - lower bound to truncate
    # max (optional) - upper bound to truncate
    # group (optional) - groups from within which to replace


    box::use(r/core[...]) 
    box::use(dplyr[...]) 

    # if min is null, just set it to the existing minimum,
    # so it doesn't do anything
    if (is.null(min)) {
      min <- min(x, na.rm = TRUE)
    }

    # same for max
    if (is.null(max)) {
      min <- max(x, na.rm = TRUE)
    }

    # get a return value
    return <- 
      # it works best in a grouped data frame
      bind_cols(x = x, min = min, max = max, group = group) %>%
        group_by(group) %>%
        mutate(x = ifelse(x > min, x, NA)) %>%
        mutate(x = ifelse(x < max, x, NA)) %>%
        mutate(
          x = ifelse(
            is.na(x), 
            sample(x[!is.na(x)], sum(is.na(x)), replace = TRUE),
            x)
        ) %>%
      ungroup() %>%
      pull(x)

    # reset original NAs to NA
    return[is.na(x)] <- NA
    return
 }


 isid <- function(df, ...) {

  # takes data frame and variables
  # stops execution if the supplied varaibles do not uniquely identify observations
  # returns data frame if they do, so that the fucntion can be used in a
  # dplyr pipeline

    box::use(r/core[...]) 
    box::use(dplyr[`%>%`,distinct])
    # if (length(unique(vec)) != length(vec)) {
    #   stop("not a valid id")
    # }

    total_rows <- 
      df %>% 
      distinct(...) %>%  
      nrow()

    unique_rows <- nrow(df)


    if (total_rows != unique_rows) {
      stop("isid encountered duplicate values for the variable(s) supplied", 
           call. = FALSE)
    } else {
      return(df)
    }



}


set_var_label <- function(data, ..., .missing = c("message", "ignore", "warning", "error")) {

  box::use(
    rlang[as_name, as_label, list2]
  )

  .missing <- match.arg(.missing)


  labels <- list2(...)
  if (is.null(names(labels)) || any(names(labels) == "")) {
    stop("All labels must be named, e.g. set_var_label(data, x = 'X label').")
  }

  for (nm in names(labels)) {
    if (!nm %in% names(data)) {
      txt <- sprintf("Column '%s' not found in data; skipped.", nm)
      switch(
        .missing,
        ignore = NULL,
        message = message(txt),
        warning = warning(txt, call. = FALSE),
        error = stop(sprintf("Column '%s' not found in data.", nm), call. = FALSE),
      )
      next
    }
    attr(data[[nm]], "label") <- labels[[nm]]
  }

  data
}


##########################
## Flextable Extensions ##
##########################

colourer <- function(domain, palette = c("transparent", "red")){

  box::use(r/core[...]) 
  box::use(scales[col_numeric])

  # this exapnds the colourer function in the helpfule for flextable::bg
  # the colourer function there had a hard-coded domain and palette,
  # this function returns a colourer function with the domain and palette
  # you supply, eg:
  # bg(ft_2, bg = colourer(0,5), part = "body")

  col_numeric(
    palette = palette,
    na.color = "transparent",
    domain = domain
  )
}

conditional_format <- function(x, .cols,
                               palette = NULL){
  # function to dynamically format a flextable, by
  # putting the min and max values in the domain for the colourer function

  box::use(r/core[...]) 
  box::use(dplyr[...])
  box::use(tibble[...])
  box::use(flextable[...])


  # get the underlying data
  df <- as_tibble(x$body$dataset)

  for (colname in .cols) {

    j <- as.formula(paste0("~`",colname,"`"))
    domain <- c(min(df[[colname]],na.rm = TRUE),
                max(df[[colname]],na.rm = TRUE))

    # update the flextable object
    x <-
      x %>%
      bg(j = j, bg = colourer(domain = domain, palette = palette), part = "body")
  }

  x
}


find_var <- function(df, string) {
  box::use(r/core[...]) 
  box::use(stringr[str_detect])

  names(df)[df |> names() |> str_detect(string)]
}


group_differences <- function(df, outcomes, group = NULL, labels = NULL, treatment, clusters = NULL, weights = NULL, controls = NULL, footer = NULL) {
  
  box::use(r/core[...]) 
  box::use(dplyr[...])
  box::use(tibble[...])
  box::use(flextable[...])
  box::use(estimatr[...])
  box::use(rlang[...])
  box::use(purrr[...])
  
  
  # tabulator messes up the order; this is to fix that
  order <-
    tibble(Indicator = outcomes) %>%
    mutate(order = row_number())
  
  # se the label for the diff column based on a group being supplied
  if (is.null(group)) {
    difflabel <- "Difference\n(SE)"
  } else {
    difflabel <- "Double diff.\n(SE)" 
  }
  
  # get the data for the colum with differences
  estimates <-
    outcomes %>%
    map(~{ 
      
      # define the arguments for lm_robust
      args <- list2(
        data = df
      )
      
      if (is.null(group)) {
        args$formula <- 
          reformulate(c(treatment, controls), response = as.name(.x))
      } else {
        args$formula <- 
          reformulate(c(paste0(treatment, " * ", group),controls), response = as.name(.x))
      }
      # add optional arguments
      if (!is.null(clusters)) {
        args$clusters <- df[[clusters]]
      }
      
      if (!is.null(weights)) {
        args$weights <- df[[weights]]
      }
      
      # run lm_robust with the provided args, and filter to what we need.
      exec(lm_robust, !!!args) %>%
        broom::tidy() %>%
        {
          if (is.null(group)) { 
            {.} %>% filter(grepl(paste0("^",treatment),term)) 
          } else {
            {.} %>%  filter(grepl(":",term)) 
          }
        } %>%
        select(estimate,std.error,p.value) %>%
        mutate(Indicator = .x)
    }) %>%
    bind_rows() %>%
    
    # combine point estimate w/ p-value
    mutate(stars = case_when(p.value < 0.001 ~ "***",
                             p.value < 0.01 ~ "**",
                             p.value < 0.05 ~ "*",
                             p.value < 0.1 ~ "*",
                             .default = "" ),
           Diff = paste0(round(estimate,2),stars,"\n(",round(std.error,2),")")) %>%
    #select(Indicator, "{difflabel}" := Diff , `Std. Error` = std.error)
    select(Indicator, "{difflabel}" := Diff)
  
  
  # get a data frame with summmary statistcs
  summstats <-
    outcomes %>%
    map(~ df %>%
          group_by(treatment,pick(group)) %>%
          summarize(Indicator = .x,
                    across(matches(paste0("^",.x,"$")),
                           list(n = ~sum(!is.na(.x)),
                                mean = ~mean(.x,na.rm = TRUE),
                                sd = ~sd(.x,na.rm=TRUE)
                                #mean = ~ weighted.mean(.x, w = weights, na.rm = TRUE),
                                #sd = ~ weighted_sd(.x, w = weights)
                           ),
                           .names = "{.fn}"))) %>%
    bind_rows()
  
  # combine the two in a flextable using tabulator
  summstats %>%
    tabulator(rows = "Indicator",
              columns = c(group,"treatment"),
              datasup_last = estimates,
              hidden_data = order,
              `N` = as_paragraph(as_chunk(n,digits=0)),
              #`Mean (SD)` =  as_paragraph(as_chunk(fmt_avg_dev(mean,
              #                  sd, digit1=2, digit2 = 2)))) %>%
              `Mean\n(SD)` =  as_paragraph(as_chunk(mean,digits=2),"\n(",as_chunk(sd,digits=2),")")) %>%
    
    # sort the data element of the tabulator object
    {
      tab <- .
      tab$data <-
        tab$data %>%
        arrange(order)
      tab
    } %>%
    as_flextable() %>%
    
    # format the flextable, so it fits an A4 page in a word document
    colformat_double(digits= 2) %>%
    {
      if (is.null(labels)) {
        {.}
      } else {
        
        {.} %>% labelizor(j =1,labels = labels, part = "all") 
      }  
    } %>%
    fontsize(size = 8 ,part = "all") %>%
    padding(padding.left = 0, padding.right = 0, part = "all") %>%
    align(j = -1, align = "center", part = "body") %>%
    align(j = -1, align = "center", part = "header") %>%
    
    autofit() %>%
    
    # add footer; goes after autofit, otherwise the table remains wide!
    add_footer_lines(paste0("Significance levels: + = 0.1, * = 0.05, ** = 0.01, *** = 0.001; ",
                            footer)) %>%
    italic(part = "footer") %>%
    fontsize(size = 6 ,part = "footer") %>%
    align(align = "left", part = "footer") %>%
    
    keep_with_next(part = "all")
  
}





generate_ids <- function(df, ..., .by = NULL) {
  # function to generate id based on variables.


  box::use(r/core[...]) 
  box::use(dplyr[...])
  box::use(rlang[...])

  # Capture the dots
  dots <- enquos(...)
  
  # Remove .by from dots
  vars <- dots[names(dots) != ".by"]
  
  # Capture the .by argument
  #by_quo <- enquo(.by)
  .by = enquo(.by)


  for (var  in vars ) {
    
    # create a name for the new ID varaible, from the variable quosure
    .level_id <- new_quosure(parse_expr(paste0(as_name(as_label(var)),"_id")))


    levels <- 
      df %>% 
      distinct( {{.by }}, {{ var }} ) %>%
      {
        enquo(.by)
        # if by is null...
        if (quo_is_null(enquo(.by))) {
          # just the rownumber
          {.} %>%
          mutate( {{ .level_id }}:= paste0(row_number()))
        } else {
          # .. else the previous id, with the rownumber appended.
          {.} %>% 
          mutate( {{ .level_id }} := paste0({{.by}}, "-",row_number()),.by = {{.by}})
        }
      }

    # merge in the leves, suppressing the annoying join by message
    suppressMessages(
      df <-
        df %>% 
        left_join(levels) %>%
        relocate({{ .level_id }}, .before = {{ var }})
    )

    # update the by for the next iteration
    .by <- .level_id

  }
  df
}


summstats <- function(df, vars, 
                      .fns =  list(
                        n = ~sum(!is.na(.x)),
                        min = ~min(.x, na.rm = TRUE),
                        p5 = ~quantile(.x, 0.05, na.rm = TRUE),
                        median = ~median(.x, na.rm = TRUE),
                        p95 = ~quantile(.x, 0.95, na.rm = TRUE),
                        max = ~max(.x, na.rm = TRUE)
                      )) {

  # function to generate dataframe with sumstats

  box::use(r/core[...]) 
  box::use(dplyr[...])
  box::use(tidyr[...])
  box::use(rlang[...])
  box::use(tidyselect[...])

  # we want to preserve grouping vars
  group_vars <- group_vars(df)

  vars <- enquo(vars)

  df %>%
    summarize(across(
      #{{ vars }},
      eval_select(quo_get_expr(vars), df) %>% names(),  
      .fns = .fns)) %>%
    pivot_longer(cols = -all_of(group_vars),
                 names_to = c("var",".value" ),
                 names_pattern = "^(.*)_(.+)$")
}

# a function to replace specific values, based on a condition
# that works well in mutate
# and works well with NAs (unlike using if_else)
replace <- function(x, value, condition = !is.na(x)) {

  box::use(r/core[...]) 
  x_new <-x
  x_new[condition] <- value

  # display changes made, making sure to include changes to/from NAW
  changes <- sum((x != x_new) | (is.na(x) != is.na(x_new)), na.rm = TRUE)
  message(paste0("Made ", changes, " changes."))

  x_new
}

