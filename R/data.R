BLANK_INCOMES <- data.frame(
  name = character(0),
  gross = integer(0),
  take_home = integer(0),
  person = character(0),
  pre_tax_deductions = integer(0)
)
BLANK_EXPENSES <- data.frame(
  name = character(0),
  category = character(0),
  amount = integer(0),
  person = character(0),
  type = character(0),
  due_month = integer(0),
  due_day = integer(0)
)
BLANK_ASSETS <- data.frame(
  name = character(0),
  category = character(0),
  value = integer(0),
  person = character(0),
  growth = numeric(0),
  contribution = integer(0),
  employer_contribution = integer(0),
  contribution_tax_type = character(0),
  income_link = character(0),
  debt_link = character(0)
)
BLANK_DEBTS <- data.frame(
  name = character(0),
  category = character(0),
  value = integer(0),
  interest_rate = numeric(0),
  payment = integer(0),
  person = character(0),
  limit = integer(0)
)
BLANK_YEARS <- data.frame(
  name = character(0),
  incomes = integer(0),
  expenses = integer(0),
  assets = integer(0),
  debts = integer(0)
)
BLANK_PERSONS <- data.frame(
  name = character(0),
  birth_date = as.Date(NULL)
)
BLANK_FINANCES <- list(
  incomes = BLANK_INCOMES,
  expenses = BLANK_EXPENSES,
  assets = BLANK_ASSETS,
  debts = BLANK_DEBTS,
  persons = BLANK_PERSONS,
  years = BLANK_YEARS
)
#' @title load_finances
#' @param finances named data_list from `finances$save_excel`. If NULL will load
#'  blank. If missing (default) it will load sample. Otherwise will use provided
#'  data.
#' @param file_path Optional. if file_path provided will load from that file. If
#' provided, will ignore any finances object provided to function
#' @export
load_finances <- function(finances, file_path = NULL) {
  if(missing(finances)){
    finances <- load_sample_finances()$data
  }
  if(is.null(finances)){
    finances <- BLANK_FINANCES
  }
  FinancialData$new(finances = finances, file_path = file_path)
}
FinancialData <- R6::R6Class(
  "FinancialData",
  active = list(
    data = function(value) {
      if (!missing(value)) {
        cli_alert_danger("`data` is read only. To change use public methods")
      }
      private$project$data
    },
    transformation = function(value) {
      if (!missing(value)) {
        cli_alert_danger("`data` is read only. To change use public methods")
      }
      private$project$transformation
    }
  ),
  public = list(
    initialize = function(finances = BLANK_FINANCES, file_path = NULL) {
      if(!is.null(file_path)){
        if(file.exists(file_path)){
          finances <- excel_to_list(file_path)
        }else{
          message("`file_path` doesn't exist... ", file_path)
        }
      }
      private$project$data <- finances
      private$project$data <- transform_data(private$project$data)
      invisible(self)
    },
    add_income = function(name,
                          gross,
                          take_home,
                          person = NA,
                          pre_tax_deductions = 0) {
      # asserts
      assert_character(name)
      # data
      private$project$data <-
        private$project$data |>
        update_entry(
          table_name = "incomes",
          entry_name = name,
          entry = transform_data_incomes(
            data.frame(
              name = name,
              gross = gross,
              take_home = take_home,
              person = person,
              pre_tax_deductions = pre_tax_deductions
            )
          )
        )
      private$project$data <- transform_data(private$project$data)
      invisible(self)
    },
    remove_incomes = function(name = NULL) {
      incomes <- private$project$data$incomes
      incomes <- incomes[which(incomes$name != name), ]
      private$project$data$incomes <- incomes
      private$project$data <- transform_data(private$project$data)
      invisible(self)
    },
    add_expense = function(name,
                           category,
                           amount,
                           person = NA,
                           type = "monthly",
                           due_month = NA,
                           due_day = 1) {
      # asserts
      assert_character(name)
      assert_choice(type, EXPENSES_CHOICES)
      # add
      private$project$data <-
        private$project$data |>
        update_entry(
          table_name = "expenses",
          entry_name = name,
          entry = transform_data_expenses(
            data.frame(
              name = name,
              category = category,
              amount = amount,
              person = person,
              type = type,
              due_month = due_month,
              due_day = due_day
            )
          )
        )
      private$project$data <- transform_data(private$project$data)
      invisible(self)
    },
    remove_expenses = function(name = NULL) {
      expenses <- private$project$data$expenses
      expenses <- expenses[which(expenses$name != name), ]
      private$project$data$expenses <- expenses
      private$project$data <- transform_data(private$project$data)
      invisible(self)
    },
    add_asset = function(name,
                         category,
                         value,
                         person = NA,
                         growth = 0,
                         contribution = 0,
                         employer_contribution = 0,
                         contribution_tax_type = "Post",
                         income_link = NA,
                         debt_link = NA) {
      # asserts
      assert_character(name)
      # data
      private$project$data <-
        private$project$data |>
        update_entry(
          table_name = "assets",
          entry_name = name,
          entry = transform_data_assets(
            data.frame(
              name = name,
              category = category,
              value = value,
              person = person,
              growth = growth,
              contribution = contribution,
              employer_contribution = employer_contribution,
              contribution_tax_type = contribution_tax_type,
              income_link = income_link,
              debt_link = debt_link
            )
          )
        )
      #if input link update income too transform
      private$project$data <- transform_data(private$project$data)
      invisible(self)
    },
    remove_assets = function(name = NULL) {
      assets <- private$project$data$assets
      assets <- assets[which(assets$name != name), ]
      private$project$data$assets <- assets
      private$project$data <- transform_data(private$project$data)
      invisible(self)
    },
    add_debt = function(name,
                        category,
                        value,
                        interest_rate,
                        payment,
                        person = NA,
                        limit = NA) {
      # asserts
      assert_character(name)
      # data
      private$project$data <-
        private$project$data |>
        update_entry(
          table_name = "debts",
          entry_name = name,
          entry = transform_data_debts(
            data.frame(
              name = name,
              category = category,
              value = value,
              interest_rate = interest_rate,
              payment = payment,
              person = person,
              limit = limit
            )
          )
        )
      # add
      private$project$data <- transform_data(private$project$data)
      invisible(self)
    },
    remove_debts = function(name = NULL) {
      debts <- private$project$data$debts
      debts <- debts[which(debts$name != name), ]
      private$project$data$debts <- debts
      private$project$data <- transform_data(private$project$data)
      invisible(self)
    },
    add_person = function(name, birth_date) {
      # asserts
      assert_character(name)
      # assert_date(birth_date)
      # data
      private$project$data <-
        private$project$data |>
        update_entry(
          table_name = "persons",
          entry_name = name,
          entry = transform_data_persons(
            data.frame(
              name = name,
              birth_date = birth_date
            )
          )
        )
      # add
      private$project$data <- transform_data(private$project$data)
      invisible(self)
    },
    remove_person = function(name = NULL) {
      persons <- private$project$data$persons
      persons <- persons[which(persons$name != name), ]
      private$project$data$persons <- persons
      private$project$data <- transform_data(private$project$data)
      invisible(self)
    },
    add_years = function(names = this_year()) {
      # asserts
      assert_character(names)
      # assert_date(birth_date)
      # data
      for (name in names){
        private$project$data <-
          private$project$data |>
          update_entry(
            table_name = "years",
            entry_name = name,
            entry = transform_data_years(
              data.frame(name = name)
            )
          )
      }
      # add
      private$project$data <- transform_data(private$project$data)
      invisible(self)
    },
    remove_years = function(name = NULL) {
      years <- private$project$data$years
      years <- years[which(years$name != name), ]
      private$project$data$years <- years
      private$project$data <- transform_data(private$project$data)
      invisible(self)
    },
    calc_incomes = function(yearly = TRUE, take_home = TRUE) {
      x <- ifelse(take_home, "take_home", "gross")
      incomes <- sum(private$project$data$incomes[[x]], na.rm = TRUE)
      if(!yearly){
        incomes <- incomes / 12
      }
      incomes
    },
    calc_expenses = function(yearly = TRUE,
                             include_debts = TRUE,
                             include_assets = TRUE) {
      expenses <- sum(private$project$data$expenses$yearly_amount, na.rm = TRUE)
      if (include_debts) {
        yearly_debt <- sum(private$project$data$debts$payment, na.rm = TRUE) * 12
        expenses <- expenses + yearly_debt
      }
      if (include_assets) {
        # yearly_growth <- sum(private$project$data$assets$yearly_growth, na.rm = TRUE)
        yearly_contribution <- sum(private$project$data$assets$contribution[which(private$project$data$assets$contribution_tax_type == "Post")], na.rm = TRUE)
        expenses <- expenses + yearly_contribution
      }
      if(!yearly){
        expenses <- expenses / 12
      }
      expenses
    },
    calc_assets = function() {
      sum(private$project$data$assets$value, na.rm = TRUE)
    },
    calc_debts= function() {
      sum(private$project$data$debts$value, na.rm = TRUE)
    },
    calc_taxes = function(yearly = TRUE) {
      gross <- private$project$data$incomes$gross
      pre_tax_deductions <- private$project$data$incomes$pre_tax_deductions
      take_home <- private$project$data$incomes$take_home
      gross[which(is.na(gross))] <- 0
      pre_tax_deductions[which(is.na(pre_tax_deductions))] <- 0
      take_home[which(is.na(take_home))] <- 0
      taxes <- sum(gross - pre_tax_deductions - take_home)
      pre_tax_deductions2 <- 0
      assets <- private$project$data$assets
      if(nrow(assets)>0){
        pre_tax_deductions2 <- assets$contribution[which(assets$contribution_tax_type == "Pre")] |>
          sum(na.rm = TRUE)
      }
      taxes <- taxes - pre_tax_deductions2
      if(!yearly){
        taxes <- taxes / 12
      }
      taxes
    },
    calc_essentials = function(yearly = TRUE,
                               categories = c("Housing",
                                              "Food",
                                              "Cars",
                                              "Insurance",
                                              "Phones")) {
      expenses <- private$project$data$expenses
      expenses <- expenses$yearly_amount[which(expenses$category %in% categories)]
      expenses <- sum(expenses, na.rm = TRUE)
      if(!yearly){
        expenses <- expenses / 12
      }
      expenses
    },
    calc_growth = function(yearly = TRUE) {
      yearly_growth <- private$project$data$assets$yearly_growth
      growth <- sum(yearly_growth, na.rm = TRUE)
      if(!yearly){
        growth <- growth / 12
      }
      growth
    },
    calc_interest = function(yearly = TRUE) {
      yearly_interest <- private$project$data$debts$yearly_interest
      interest <- sum(yearly_interest, na.rm = TRUE)
      if(!yearly){
        interest <- interest / 12
      }
      interest
    },
    calc_left_over = function(yearly = TRUE,
                              include_debts = TRUE,
                              include_assets = TRUE) {
      incomes <- self$calc_incomes(yearly = yearly)
      expenses <- self$calc_expenses(yearly = yearly,
                                     include_debts = include_debts,
                                     include_assets = include_assets)
      incomes - expenses
    },
    calc_net_worth = function() {
      self$calc_assets() - self$calc_debts()
    },
    make_sankey = function(yearly = TRUE,
                           include_interest = FALSE,
                           include_assets = TRUE,
                           include_debts = TRUE) {
      incomes <- private$project$data$incomes
      expenses <- private$project$data$expenses
      assets <- private$project$data$assets
      debts <- private$project$data$debts
      flow_df <- data.frame(from = character(0),
                            to = character(0),
                            value = integer(0)) |> as_tibble()
      debt_expenses <- get_debt_expenses(private$project$data)
      if (nrow(debt_expenses) > 0) {
        expenses <- expenses |> dplyr::bind_rows(debt_expenses)
        debt_expenses$value <- debt_expenses$yearly_amount |> as.integer()
        debt_expenses$from <- debt_expenses$category
        debt_expenses$to <- debt_expenses$name
        flow_df <- flow_df |> dplyr::bind_rows(debt_expenses[, c("from", "to", "value")])
      }
      if (!yearly) {
        incomes$take_home <- incomes$take_home / 12
        incomes$estimated_tax <- incomes$estimated_tax / 12
        incomes$pre_tax_deductions <- incomes$pre_tax_deductions / 12
        incomes$pre_tax_contributions <- incomes$pre_tax_contributions / 12
        incomes$pre_tax_employer_contributions <- incomes$pre_tax_employer_contributions / 12
        expenses$yearly_amount <- expenses$yearly_amount / 12
        assets$employer_contribution <- assets$employer_contribution / 12
        assets$contribution <- assets$contribution / 12
        assets$yearly_growth <- assets$yearly_growth / 12
        debts$yearly_payment <- debts$yearly_payment / 12
        debts$yearly_interest <- debts$yearly_interest / 12
        flow_df$value <- flow_df$value / 12
      }
      nodes <- tibble( # need to account for same names accross tables
        name = c(
          incomes$name,
          paste0(incomes$name, " Employer"),
          "Taxes",
          "Pre-Tax Deductions",
          "Combined Income",
          expenses$category,
          "Total Expenses",
          debts$name,
          assets$name,
          "Total Debt",
          "Left Over",
          "Total Assets"
        )
      ) |>
        dplyr::distinct() |>
        dplyr::mutate(id = dplyr::row_number() - 1)
      assest_sum <- sum(assets$value, na.rm = TRUE)
      debt_sum <- sum(debts$value, na.rm = TRUE)
      expenses_sum <- sum(expenses$yearly_amount, na.rm = TRUE)
      income_sum <- sum(incomes$take_home, na.rm = TRUE)
      pre_tax_assets <- assets[which(assets$contribution_tax_type == "Pre"), ]
      post_tax_assets <- assets[which(assets$contribution_tax_type == "Post"), ]
      pre_tax <- sum(pre_tax_assets$contribution, na.rm = TRUE)
      post_tax <- sum(post_tax_assets$contribution, na.rm = TRUE)
      estimated_tax <- sum(incomes$estimated_tax, na.rm = TRUE)
      # effective_tax_rate <- sum(incomes$estimated_tax, na.rm = TRUE)
      left_over <-  income_sum - expenses_sum - post_tax
      employer_contributions <- sum(incomes$pre_tax_employer_contributions, na.rm = T)
      links <- dplyr::bind_rows(
        # Income → Combined
        tibble(
          source = get_id(nodes, incomes$name),
          target = get_id(nodes, "Combined Income"),
          value  = incomes$take_home
        ),
        # Income → Taxes
        tibble(
          source = get_id(nodes, incomes$name),
          target = get_id(nodes, "Taxes"),
          value  = incomes$estimated_tax
        ),
        # Income → Pre-Tax Deductions
        tibble(
          source = get_id(nodes, incomes$name),
          target = get_id(nodes, "Pre-Tax Deductions"),
          value  = incomes$pre_tax_deductions
        ),
        # Income → Asset Pre tax
        tibble(
          source = get_id(nodes, pre_tax_assets$income_link),
          target = get_id(nodes, pre_tax_assets$name),
          value  = pre_tax_assets$contribution
        ),
        # Employer → Asset Pre tax
        tibble(
          source = get_id(nodes, paste0(pre_tax_assets$income_link, " Employer")),
          target = get_id(nodes, pre_tax_assets$name),
          value  = pre_tax_assets$employer_contribution
        ),
        # Combined → Total Expenses
        tibble(
          source = get_id(nodes,"Combined Income"),
          target = get_id(nodes,"Total Expenses"),
          value  = expenses$yearly_amount |> sum(na.rm = TRUE)
        ),
        # Combined → Left Over
        tibble(
          source = get_id(nodes, "Combined Income"),
          target = get_id(nodes, "Left Over"),
          value  = left_over
        ),
        # # tibble(
        # #   source = get_id(nodes,"Combined Income"),
        # #   target = get_id(nodes,"Total Assets"),
        # #   value  = sum(incomes$value) |> magrittr::subtract(
        # #     expenses$value |> sum(na.rm = TRUE)
        # #   )
        # # ),
        # # Combined → post_tax_assets
        tibble(
          source = get_id(nodes, "Combined Income"),
          target = get_id(nodes, post_tax_assets$name),
          value  = post_tax_assets$contribution
        ),
        # Total Expenses → Expense categories
        tibble(
          source = get_id(nodes, "Total Expenses"),
          target = get_id(nodes, expenses$category),
          value  = expenses$yearly_amount
        ),
        # # Expense categories → Accounts (FLOW)
        tibble(
          source = get_id(nodes, flow_df$from),
          target = get_id(nodes, flow_df$to),
          value  = flow_df$value
        )
      )
      if(include_assets){
        links <- links |>
          dplyr::bind_rows(
            tibble(
              source = get_id(nodes, assets$name),
              target = get_id(nodes, "Total Assets"),
              value  = assets$value |> as.integer()
            )
          )
        if(include_interest) {
          links <- links |>
            dplyr::bind_rows(
              tibble(
                source = get_id(nodes, assets$name),
                target = get_id(nodes, assets$name),
                value  = assets$yearly_growth
              )
            )
        }
      }
      if(include_debts){
        links <- links |>
          dplyr::bind_rows(
            tibble(
              source = get_id(nodes, debts$name),
              target = get_id(nodes, "Total Debt"),
              value  = debts$value
            )
          )
        if(include_interest) {
          links <- links |>
            dplyr::bind_rows(
              tibble(
                source = get_id(nodes, debts$name),
                target = get_id(nodes, debts$name),
                value  = debts$yearly_interest
              )
            )
        }
      }
      links <- links[which(links$value > 0), ]
      plotly::plot_ly(
        type = "sankey",
        arrangement = "freeform",
        node = list(
          label = nodes$name,
          pad = 15,
          thickness = 20
        ),
        link = list(
          source = links$source,
          target = links$target,
          value  = links$value
        )
      )
    },
    make_treemap = function(yearly = TRUE,
                            include_assets = TRUE,
                            include_debts = TRUE) {
      incomes <- private$project$data$incomes
      expenses <- private$project$data$expenses
      assets <- private$project$data$assets
      debts <- private$project$data$debts
      if (!yearly) {
        incomes$take_home <- incomes$take_home / 12
        expenses$yearly_amount <- expenses$yearly_amount / 12
        assets$contribution <- assets$contribution / 12
        debts$yearly_payment <- debts$yearly_payment / 12
        debts$yearly_interest <- debts$yearly_interest / 12
      }
      pre_tax_assets <- assets[which(assets$contribution_tax_type == "Pre"), ]
      post_tax_assets <- assets[which(assets$contribution_tax_type == "Post"), ]
      assets$parent <- "Assests"
      assets$annual_contribution <- assets$contribution
      assets$label <- assets$name
      assets$color <- "#15BF34"
      debts$parent <- "Debt"
      debts <- debts[which(debts$value > 0), ]
      debts$label <- paste0(debts$name, " - ", round(debts$interest_rate *
                                                       100, 1), " %")
      debts$color <- "#EB7E00"
      expenses$parent <- "Expenses"
      expenses$value <- expenses$yearly_amount
      expenses$label <- expenses$name
      expenses$color <- "#DBAA76"
      add_on <- debts[which(debts$yearly_payment > 0), ]
      if (nrow(add_on) > 0) {
        add_on <- data.frame(
          parent = "Expenses",
          value = add_on$yearly_payment,
          label = paste0("Payments for ", add_on$name),
          color = add_on$color
        )
        expenses <- expenses |> dplyr::bind_rows(add_on)
      }
      add_on <- assets[which(assets$contribution > 0 &
                               assets$contribution_tax_type == "Post"), ]
      if (nrow(add_on) > 0) {
        add_on <- data.frame(
          parent = "Expenses",
          value = add_on$contribution,
          label = paste0("Payments for ", add_on$name),
          color = add_on$color
        )
        expenses <- expenses |> dplyr::bind_rows(add_on)
      }
      expenses_order <- expenses$value |> order(decreasing = TRUE)
      expenses <- expenses[expenses_order, ]
      incomes$parent <- "Income"
      incomes$value <- incomes$take_home
      incomes$label <- incomes$name
      incomes$color <- "#00E808"
      assest_sum <- sum(assets$value, na.rm = TRUE)
      debt_sum <- sum(debts$value, na.rm = TRUE)
      expenses_sum <- sum(expenses$value, na.rm = TRUE)
      income_sum <- sum(incomes$value, na.rm = TRUE)
      pre_tax <- sum(pre_tax_assets$contribution, na.rm = TRUE)
      post_tax <- sum(post_tax_assets$contribution, na.rm = TRUE)
      left_over <-  income_sum - expenses_sum
      annual_interest <- sum(debts$yearly_interest, na.rm = TRUE)
      annual_payments <- sum(debts$yearly_payment, na.rm = TRUE)
      #current payment
      (debt_sum / (annual_payments - annual_interest))
      # max repayment
      (debt_sum / (annual_payments - annual_interest + left_over))
      total_scale <-  income_sum
      final_df <- dplyr::bind_rows(
        tibble(
          label = "Expenses",
          parent = "Income",
          value = expenses_sum
        ),
        tibble(
          label = "Left Over",
          parent = "Income",
          value = left_over
        ),
        tibble(
          label = "Income",
          parent = "Total",
          value = income_sum
        ),
        expenses |> dplyr::transmute(
          label = label,
          parent = parent,
          value = value
        )
      )
      if (include_assets) {
        total_scale <- total_scale + assest_sum
        final_df <- final_df |>
          dplyr::bind_rows(
            tibble(
              label = "Assests",
              parent = "Total",
              value = assest_sum
            ),
            assets |> dplyr::transmute(
              label = label,
              parent = parent,
              value = value
            )
          )
      }
      if (include_debts) {
        total_scale <- total_scale + debt_sum
        final_df <- final_df |>
          dplyr::bind_rows(
            tibble(
              label = "Debt",
              parent = "Total",
              value = debt_sum
            ),
            debts |> dplyr::transmute(
              label = label,
              parent = parent,
              value = value
            )
          )
      }
      final_df <- tibble(label = "Total",
                         parent = "",
                         value = total_scale) |>  dplyr::bind_rows(final_df)
      plotly::plot_ly(
        final_df,
        type = "treemap",
        labels = ~ label,
        parents = ~ parent,
        values = ~ value,
        branchvalues = "total",
        textinfo = "label+value+percent parent"
        # color = ~color
      )
    },
    save_excel = function(dir,
                          file = "finances",
                          transform = TRUE) {
      save_this <- process_df_list(self$data)
      if (!transform) {
        save_this <- untransform_data(save_this)
      }
      list_to_excel(input = save_this,
                    dir = dir,
                    file = file)
    },
    print = function(...) {
      str(self$data)
    }
  ),
  private = list(project = list(data = NULL))
)
this_year <- function(){
  x <- as.character(Sys.Date()) |> strsplit("-") |> unlist()
  x[[1]]
}
get_debt_expenses <- function(data_list) {
  debts <- data_list$debts
  expenses <- data_list$expenses
  debt_expenses <- debts[which(debts$value > 0), ]
  debt_expenses <- debt_expenses[which(debt_expenses$yearly_payment > 0), ]
  if (nrow(debt_expenses) > 0) {
    debt_expenses$category <- "Debt"
    debt_expenses$amount <- debt_expenses$payment
    debt_expenses$monthly_amount <- debt_expenses$payment
    debt_expenses$yearly_amount <- debt_expenses$payment * 12
    debt_expenses <- debt_expenses[, c("name",
                                       "category",
                                       "amount",
                                       "yearly_amount",
                                       "monthly_amount")]
  }
  debt_expenses
}
make_expense_summary <- function(data_list) {
  debt_expenses <- get_debt_expenses(data_list)
  expenses <- data_list$expenses
  if (nrow(debt_expenses) > 0) {
    expenses <- expenses |> dplyr::bind_rows(debt_expenses)
  }
  expenses  |>
    dplyr::group_by(category) |>
    dplyr::summarise(yearly_amount = sum(yearly_amount, na.rm = TRUE),
                     .groups = "drop") |>
    dplyr::arrange(-yearly_amount)
}
update_entry <- function(data_list, table_name, entry_name, entry) {
  old <- data_list[[table_name]]
  new <- old[which(old$name != entry_name), ] |> dplyr::bind_rows(entry)
  data_list[[table_name]] <- new
  data_list
}
transform_data_incomes <- function(incomes) {
  if(!is_something(incomes)){
    return(incomes)
  }
  suppressWarnings({
    incomes$name <- as.character(incomes$name)
    incomes$gross <- as.integer(incomes$gross)
    incomes$pre_tax_deductions <- as.integer(incomes$pre_tax_deductions)
    incomes$take_home <- as.integer(incomes$take_home)
    incomes$monthly_gross <- as.integer(incomes$gross / 12)
    incomes$monthly_amount <- as.integer(incomes$take_home / 12)
    incomes <- incomes[order(incomes$gross, decreasing = TRUE), ]
    incomes
  })
}
transform_data_expenses <- function(expenses) {
  if (!is_something(expenses)) {
    return(expenses)
  }
  suppressWarnings({
    expenses$name <- as.character(expenses$name)
    expenses$category <- as.character(expenses$category)
    expenses$amount <- as.integer(expenses$amount)
    expenses$type <- as.character(expenses$type)
    expenses$due_month <- as.integer(expenses$due_month)
    expenses$due_day <- as.integer(expenses$due_day)
    # expenses <- BLANK_EXPENSES # assert
    expenses$yearly_amount <- seq_along(expenses$amount) |>
      lapply(function(i) {
        amount <- expenses$amount[i]
        switch (
          expenses$type[i],
          yearly = amount,
          biannual = amount * 2,
          monthly = amount * 12,
          daily = amount *  as.numeric(lubridate::dyears(1), "days"),
          weekly = amount * as.numeric(lubridate::dyears(1), "weeks")
        )
      }) |> unlist() |>
      as.integer()
    expenses$monthly_amount <- as.integer(expenses$yearly_amount / 12)
    expenses <- expenses[order(expenses$yearly_amount, decreasing = TRUE), ]
    expenses
  })
}
EXPENSES_CHOICES <- c("monthly", "yearly", "biannual", "daily", "weekly")
transform_data_assets <- function(assets) {
  if (!is_something(assets)) {
    return(assets)
  }
  # expenses <- BLANK_EXPENSES # assert
  suppressWarnings({
    assets$name <- as.character(assets$name)
    assets$value <- as.integer(assets$value)
    assets$growth <- as.numeric(assets$growth)
    assets$contribution <- as.integer(assets$contribution)
    assets$employer_contribution <- as.integer(assets$employer_contribution)
    assets$contribution_tax_type <- as.character(assets$contribution_tax_type)
    assets$total_yearly_contribution <-  assets$contribution + assets$employer_contribution
    assets$income_link <- as.character(assets$income_link)
    assets$yearly_growth <- as.integer(assets$value * assets$growth)
    assets$three_years_growth <- con_interest_month_contrib(
      P = assets$value,
      m = assets$total_yearly_contribution / 12,
      r = assets$growth,
      t = 3
    ) |> as.integer()
    assets$five_years_growth <- con_interest_month_contrib(
      P = assets$value,
      m = assets$total_yearly_contribution / 12,
      r = assets$growth,
      t = 5
    ) |> as.integer()
    assets$ten_years_growth <- con_interest_month_contrib(
      P = assets$value,
      m = assets$total_yearly_contribution / 12,
      r = assets$growth,
      t = 10
    ) |> as.integer()
    assets$twenty_years_growth <- con_interest_month_contrib(
      P = assets$value,
      m = assets$total_yearly_contribution / 12,
      r = assets$growth,
      t = 20
    ) |> as.integer()
    assets$thirty_years_growth <- con_interest_month_contrib(
      P = assets$value,
      m = assets$total_yearly_contribution / 12,
      r = assets$growth,
      t = 30
    ) |> as.integer()
    assets$total_yearly_contribution
    assets <- assets[order(assets$value, decreasing = TRUE), ]
    assets
  })
}
transform_data_debts <- function(debts) {
  if (!is_something(debts)) {
    return(debts)
  }
  # debts assert
  suppressWarnings({
    debts$name <- as.character(debts$name)
    debts$value <- as.integer(debts$value)
    debts$limit <- as.integer(debts$limit)
    debts$interest_rate <- as.numeric(debts$interest_rate)
    debts$payment <- as.integer(debts$payment)
    debts$yearly_payment <- as.integer(debts$payment * 12)
    debts$yearly_interest <- as.integer(debts$value * debts$interest_rate)
    debts$yearly_principal <- debts$yearly_payment - debts$yearly_interest
    debts$yearly_change <- (debts$value - debts$yearly_principal) * debts$interest_rate
    debts$monthly_interest <- debts$yearly_interest / 12
    debts$years_to_payoff <- debts$name |>
      seq_along() |>
      lapply(function(i) {
        years_to_payoff(
          debt = debts$value[i],
          rate = debts$interest_rate[i],
          yearly_payment = debts$yearly_payment[i]
        )
      }) |> unlist() |>
      as.integer()
    debts <- debts[order(debts$value, decreasing = TRUE), ]
    debts
  })
}
transform_data_persons <- function(persons) {
  if (!is_something(persons)) {
    return(persons)
  }
  # debts assert
  suppressWarnings({
    persons$name <- as.character(persons$name)
    persons$birth_date <- persons$birth_date |> openxlsx2::convert_date() |> as.Date()
    persons$age_today <- persons$birth_date |> lapply(function(birth_date) {
      age(birth_date)
    }) |> unlist() |> as.integer()
    persons <- persons[order(persons$birth_date, decreasing = TRUE), ]
    persons
  })
}
transform_data_years <- function(years) {
  if (!is_something(years)) {
    return(years)
  }
  # years assert
  suppressWarnings({
    years$name <- as.character(years$name)
    years$incomes <- as.integer(NA)
    years$expenses <- as.integer(NA)
    years$assets <- as.integer(NA)
    years$debts <- as.integer(NA)
    years$networth <- years$assets - years$debts
    years$left_over <- years$incomes - years$expenses
    years
  })
}
transform_data <- function(data_list) {
  data_list$incomes <- transform_data_incomes(data_list$incomes)
  data_list$expenses <- transform_data_expenses(data_list$expenses)
  data_list$assets <- transform_data_assets(data_list$assets)
  data_list$debts <- transform_data_debts(data_list$debts)
  data_list$incomes$pre_tax_contributions <- data_list$incomes$name |>
    lapply(function(income_name) {
      the_row <- which(data_list$assets$income_link == income_name)
      if (length(the_row) == 0) {
        return(0)
      }
      data_list$assets$contribution[the_row]
    }) |> unlist() |> as.integer()
  data_list$incomes$pre_tax_employer_contributions <- data_list$incomes$name |>
    lapply(function(income_name) {
      the_row <- which(data_list$assets$income_link == income_name)
      if (length(the_row) == 0) {
        return(0)
      }
      data_list$assets$employer_contribution[the_row]
    }) |> unlist() |> as.integer()
  data_list$incomes$taxable_income <- data_list$incomes$gross -
    data_list$incomes$pre_tax_deductions -
    data_list$incomes$pre_tax_contributions
  data_list$incomes$estimated_tax <- data_list$incomes$taxable_income -
    data_list$incomes$take_home
  data_list$persons <- transform_data_persons(data_list$persons)
  data_list$years <- transform_data_years(data_list$years)
  data_list
}
untransform_data <- function(data_list) {
  data_list$incomes <- data_list$incomes[, names(BLANK_INCOMES)]
  data_list$expenses <- data_list$expenses[, names(BLANK_EXPENSES)]
  data_list$assets <- data_list$assets[, names(BLANK_ASSETS)]
  data_list$debts <- data_list$debts[, names(BLANK_DEBTS)]
  all_character_cols_list(data_list)
}
all_character_cols <- function (DF) {
  as.data.frame(lapply(DF, as.character))
}
all_character_cols_list <- function (list) {
  lapply(list, all_character_cols)
}
load_sample_finances <- function() {
  x <- FinancialData$new()
  # income
  x$add_income(
    name = "Income 1",
    gross = 82000,
    take_home = 60000,
    person = NA,
    pre_tax_deductions = 5000
  )
  x$add_income(
    name = "Income 2",
    gross = 80000,
    take_home = 58000,
    person = NA,
    pre_tax_deductions = 5000
  )
  # expenses
  x$add_expense(name = "Rent",
                category = "Housing",
                amount = 2000)
  x$add_expense(name = "Gym",
                category = "Health",
                amount = 65)
  x$add_expense(name = "Pet Insurance",
                category = "Health",
                amount = 80)
  x$add_expense(name = "Spotify",
                category = "Media",
                amount = 17)
  # assets
  x$add_asset(
    name = "Checking",
    category = "Cash",
    value = 5000
  )
  x$add_asset(
    name = "Emergency Fund",
    category = "Cash",
    value = 3000
  )
  x$add_asset(
    name = "Car 1",
    category = "Vehicle",
    value = 6000,
    growth = -0.1
  )
  x$add_asset(
    name = "Car 2",
    category = "Vehicle",
    value = 15000,
    growth = -0.1
  )
  x$add_asset(
    name = "Retirement 1",
    category = "Retirement",
    value = 11000,
    growth = 0.10,
    contribution = 5719,
    employer_contribution = 7310,
    contribution_tax_type = "Pre",
    income_link = "Income 1"
  )
  x$add_asset(
    name = "Retirement 2",
    category = "Retirement",
    value = 40000,
    growth = 0.10,
    contribution = 2000,
    employer_contribution = 1000,
    contribution_tax_type = "Pre",
    income_link = "Income 2"
  )
  x$add_asset(
    name = "IRA 1",
    category = "Retirement",
    value = 3000,
    growth = 0.10,
    contribution = 7500,
    employer_contribution = 0
  )
  x$add_asset(
    name = "IRA 2",
    category = "Retirement",
    value = 1000,
    growth = 0.10,
    contribution = 7500,
    employer_contribution = 0
  )
  x$add_asset(
    name = "Primary House",
    category = "Property",
    value = 400000,
    growth = 0.04,
    debt_link = "Mortgage"
  )
  x$add_asset(
    name = "Life Insurance Cash Value",
    category = "Insurance",
    value = 18000,
    growth = 0.10,
    contribution = 276
  )
  # debts
  x$add_debt(
    name = "Federal Student Loan 1",
    category = "Student Loan",
    value = 350000,
    interest_rate = 0.056,
    payment = 442,
    person = "Brandon"
  )
  x$add_debt(
    name = "Federal Student Loan 2",
    category = "Student Loan",
    value = 135000,
    interest_rate = 0.065,
    payment = 360,
    person = "Katie"
  )
  x$add_debt(
    name = "Private Student Loan 2",
    category = "Student Loan",
    value = 130000,
    interest_rate = 0.046,
    payment = 1090,
    person = "Brandon"
  )
  x$add_debt(
    name = "Mortgage",
    category = "Mortgage",
    value = 350000,
    interest_rate = 0.07,
    payment = 3322
  )
  x$add_debt(
    name = "AmEx",
    category = "Credit Card",
    value = 5000,
    interest_rate = 0.27,
    payment = 0,
    limit = 26000
  )
  # person
  x$add_person("Brandon","1993-11-01")
  x$add_person("Katie","1995-11-01")
  # years
  x$add_years()
  x
}
