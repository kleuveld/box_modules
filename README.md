# Introduction

[This repo](https://github.com/kleuveld/box_modules) contains two R scripts with helper functions, utils.R and plots.R and (see function index).
These scripts can be called using the [`box`](https://github.com/klmr/box) package, 
in effect working just like a 

# How to use

- [Read how to use the box package](https://klmr.me/box/articles/box.html).
- Clone this repo, or copy the files anywhere on your device, for example: `c:\path\to\box_modules`
- add `options('box.path' = "C:/path/to/")`  to
 [`~/.Rprofile`](https://support.posit.co/hc/en-us/articles/360047157094-Managing-R-with-Rprofile-Renviron-Rprofile-site-Renviron-site-rsession-conf-and-repos-conf) 
 (NB: that's the parent folder of the folder where your scripts are in!)
- In the script where you want to use a function use `box::use(box_modules/utils)` so the functions are loaded.
- Call the function using the form `script$function()`, 
so for example to winsorize a variable use `mutate(var = utils$winsorize(var)`
- To find the modules using [`here`](https://here.r-lib.org/),
make sure the modules are within your project folder and
add `options(box.path = here::here(""))` to the 
`.Rprofile` of your project. Use `box::use(relativepath/to/box_modules/utils)`
to load a module, where the relative path starts at the project root.

# Function index

For now you'll need to have a look at the actual function to see how to use them.
Better documentation may be coming.

- utils.R: utility function to manage data. 
   - create_codebook: creates a "codebook"-dataframe containing variable labels and summ stats of data frame.
   - winsorize: winsorize a vector
   - count_label: adds counts to the labels of factors, useful for some plots
   - truncate_sample: truncates a vector by resampling out-of-bounds observations
   from within-bounds observations. Useful for generating fake data.
   - isid: checks if a data frame is uniquely identified by the variables 
   supplied, and stops executing scripts if it is not.
   Useful after generating ID codes to ensure they are valid.
   - set_var_label: set a varlabel for a variable; can be used with `get_labels()` from `plots.R` to automatically label axes.
   Example use: `df |> set_var_label(land = "Land holdings (ha)")`
   - colourer: for generating a function that can be used in flextable::bg(),
   based on a domain and palette supplied as arguments:
   Example use: `bg(ft_2, bg = utils$colourer(domain = c(0,5), palette = c("transparent","red), part = "body")`
   - conditional_format: for colouring flextable columns, based on actual data.
   Example use: `utils$conditional_format(ft_2, .cols = c("var1"."var2"), palette = c("red","transparent","red"))`
  - group_differences: table of differences in means between groups
  - generate_ids: function to generate ID codes. `generate_ids(province, village)` will
  generate `province_id` (1,2,3,...) and `village_id` (1-1,1-2,...)
  - summstats: generates a tibble of summary statistics.
  example use: `df |> sumstats(c(var1,var2))` or custom functions:
  `df |> sumstats(c(var1,var2), .fns = list(min = ~min(.x, na.rm = TRUE),max = ~max(.x, na.rm = TRUE))`
  - replace: attempt to have something that works like Stata's replace.
- plots.R: plots:
  - stacked_bar_plot: a stacked bar chart.
  - stacked_bar_plot_wur: the same, but in WUR housestyle. Requires the `[ggthemewur](https://git.wur.nl/wmrkdown/ggthemewur)` package.
  - wur_theme: my attempt to make plots consistent with the 2025 WUR housestyle (beta!)
  - scale_colour_wur: discrete scale using wur colors (beta!)
  - get_labels(): automatically replaces x, y, fill and colour labels with the labels for the associated variables.
  (Only if they haven't been defined using `labs()` already.) 
- odk_helpers.R
  - load_data(): get data exported by `ruODK::submission_export()`, load and label it. Arguments:
    - data_loc: the location where `ruODK` put your data.
    - form_id: the form_id
    - form_schema: the schema of the form. Defaults to `ruODK::form_schema()`
    - xlsform: the xlsform that contains your form definition.
  Returns a list of dataframes.
  - reshape_subtable: takes a dataframe, and pivots it wider to the shape of its parent.
  - merge_subtables: create one wide dataset of a table and all its subtables.
Arguments:
    - .data: list as outputed by `load_data()`
    - table: name of the table to merge subtables to. 
Defaults to "main", to create one wide data frame of the entire data set.
    - form_schema: the schema of the form. Defaults to `ruODK::form_schema()`
  - get_group_duration: get durations of groups from the audit log.  Arguments:
    - audit_log: path to audit log csv
    - group: group name to get duration of 
    - winsorize: set to TRUE to winsorize durations. Defaults to FALSE. 
  Requires the utlis.R file to be present in the same folder.
- quarto_word_tables.R: fixes rendering of tables with captions to word. Add following:
```R
  box::use(box_modules/quarto_word_tables)
  quarto_word_tables$init_word_print_methods()
```