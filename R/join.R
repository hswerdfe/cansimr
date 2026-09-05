

cansim_special_join <- function(a, b, 
        how = 'inner', 
        dguid_join = c('dguid', 'dguid'), 
        ref_time_join = c('ref_date','ref_date'), 
        sex_gender_join = c('gender', 'gender'), 
        age_join = c('age_at_marriage', 'age_group'), 
        other_columns  = NULL, 
        suffix = c('_a', '_b'),
        key = c(NA, NA)
      ){
  #a <- cansim_get('39-10-0057') |> cansim_table_filter(uom == 'Number') |> mutate(.key = row_number())
  #b <- cansim_get('17-10-0005')    
  if (is.na(key[1])){
    key[1] <- '.key'
    a <- a |> mutate(.key = row_number())  
  }
  if (is.na(key[2])){
    key[2] <- '.key'
    b <- b |> mutate(.key = row_number())  
  }  
  

  if (nrow(b |> count(!!sym(key[2])) |> filter(n > 1)) > 0){
    glue_stop('Error dataframe `b` has multiple keys in column `{key[2]}`')
  }
  if (nrow(a |> count(!!sym(key[a1])) |> filter(n > 1)) > 0){
    glue_stop('Error dataframe `a` has multiple keys in column `{key[1]}`')
  }

  # exact_by_cols <- c(
  #   ref_time_join[2],
  #   dguid_join[2],
  #   sex_gender_join[2],
  #   age_join[2]
  # )
  # names(exact_by_cols) <- c(
  #   ref_time_join[1],
  #   dguid_join[1],
  #   sex_gender_join[1],
  #   age_join[1]
  # )
  # exact_matches <- inner_join(
  #   a, b, 
  #   by = exact_by_cols,
  #   suffix = suffix
  # )


  if (!is.null(dguid_join) | !any(is.na(dguid_join))){
    dguids_walker <- link_dguids(dguid_a = a[[dguid_join[1]]], dguid_b = b[[dguid_join[2]]], suffix = suffix)
  }else{
    dguids_walker <- NULL
  }

   
  attr(a, 'metadata')
  if (!is.null(ref_time_join) | !any(is.na(ref_time_join))){
    ref_time_walker <- link_ref_time(ref_time_a = a[[ref_time_join[1]]], ref_time_b = b[[ref_time_join[2]]], suffix = suffix)
  }else{
    ref_time_walker <- NULL
  }

  if (!is.null(sex_gender_join) | !any(is.na(sex_gender_join))){
    gender_walker <- link_gender(gender_a = a[[sex_gender_join[1]]], gender_b = b[[sex_gender_join[2]]], suffix = suffix, language = language)
  }else{
    gender_walker <- NULL
  }



  if (!is.null(age_join) | !any(is.na(age_join))){
    age_walker <- link_age(age_a = a[[age_join[1]]], age_b = b[[age_join[2]]], suffix = suffix, language = language)
  }else{
    age_walker <- NULL
  }  




  gender_walker <- link_gender(gender_a= a[[sex_gender_join[1]]], gender_b = b[[sex_gender_join[2]]])

  age_walker <- link_age(age_a = a[[age_join[1]]], age_b = b[[age_join[2]]], suffix = suffix)


  a_age <- 
    a |>
      select(
        all_of(c('.key', age_join[1]))
      ) |>
      rename(!!sym(glue('original{suffix[1]}')) := age_join[1]) |>

      inner_join(
        age_walker |> select(glue('original{suffix[1]}'), glue('original{suffix[2]}')), 
        by = join_by(
          !!rlang::sym(glue('original{suffix[1]}'))
        )
      ) 
  
  b_age <- 
    b |>
      select(
        all_of(c('.key', age_join[2]))
      ) |>
      rename(!!sym(glue('original{suffix[2]}')) := age_join[2]) |>
      inner_join(
        age_walker |> select(glue('original{suffix[1]}'), glue('original{suffix[2]}')), 
        by = join_by( 
          !!rlang::sym(glue('original{suffix[2]}'))
        )
      ) 
  
  a_dguid <- 
    a |>
      select(
        all_of(c('.key', dguid_join[1]))
      ) |>
      rename(!!sym(glue('original{suffix[1]}')) := dguid_join[1]) |>
      inner_join(
        dguids_walker |> select(glue('original{suffix[1]}'), glue('original{suffix[2]}')), 
        by = join_by(!!rlang::sym(glue('original{suffix[1]}'))
        )
      ) 
  
  b_dguid <- 
    b |>
      select(
        all_of(c('.key', dguid_join[2]))
      ) |>
      rename(!!sym(glue('original{suffix[2]}')) := dguid_join[2]) |>
      inner_join(
        dguids_walker |> select(glue('original{suffix[1]}'), glue('original{suffix[2]}')), 
        by = join_by(!!sym(glue('original{suffix[2]}'))
        )
      ) 
    


  a_gender <- 
    a |>
      select(
        all_of(c('.key', sex_gender_join[1]))
      ) |>
      rename(!!sym(glue('original{suffix[1]}')) := sex_gender_join[1]) |>    
      inner_join(
        gender_walker |> select(glue('original{suffix[1]}'), glue('original{suffix[2]}')), 
        by = join_by(
         !!rlang::sym(glue('original{suffix[1]}'))
        )
      ) 
    


  b_gender <- 
    b |>
      select(
        all_of(c('.key', sex_gender_join[2]))
      ) |>
      rename(!!sym(glue('original{suffix[2]}')) := sex_gender_join[2]) |>    
      inner_join(
        gender_walker |> select(glue('original{suffix[1]}'), glue('original{suffix[2]}')), 
        by = join_by(
          !!rlang::sym(glue('original{suffix[2]}'))
        )
      ) 
  
  
  
  final_join_keys <- 
    inner_join(
      a_age |> rename_all(~{str_replace(.x, pattern = '^original', replacement = 'age')}) |>
        inner_join(
          a_dguid |> rename_all(~{str_replace(.x, pattern = '^original', replacement = 'dguid')}),
          by = '.key'
        ) |>
        inner_join(
          a_gender |> rename_all(~{str_replace(.x, pattern = '^original', replacement = 'gender')}),
          by = '.key'
        ),

      b_age |> rename_all(~{str_replace(.x, pattern = '^original', replacement = 'age')}) |>
        inner_join(
          b_dguid |> rename_all(~{str_replace(.x, pattern = '^original', replacement = 'dguid')}),
          by = '.key'
        ) |>
        inner_join(
          b_gender |> rename_all(~{str_replace(.x, pattern = '^original', replacement = 'gender')}),
          by = '.key'
        )  ,
        by = join_by('age_b','age_a','dguid_b','dguid_a','gender_b','gender_a')    ,
        suffix = suffix
      ) |>
    select(paste0('.key', suffix)) |>
    distinct()
  
  
  
  

  link_age <- function(age_a, age_b){
     u_age_a <- age_a |> unique()
     u_age_b <- age_b |> unique()
    
    
  }
  

  a$gender
  b$gender
  a_remaining <- 
    a |>
    anti_join(
      exact_matches, 
      by = c('.key' = paste0('.key', suffix[1]))
    )
  b_remaining <- 
    b |>
    anti_join(
      exact_matches, 
      by = c('.key' = paste0('.key', suffix[2]))
    )
  join_dguids(
      a = a_remaining |> select(.key, dguid)
      b = b_remaining |> select(.key, dguid)
  )
  a_remaining |> distinct(dguid)
  b_remaining |> distinct(dguid)
  exact_dguid <- 
    inner_join(
  
      a_remaining |> select(.row_id_a, dguid) |> filter(!is.na(dguid)),
      b_remaining |> select(.row_id_b, dguid) |> filter(!is.na(dguid)), 
      by = 'dguid'
    )

a_remaining |> distinct(ref_date)
  inner_join(
    a_remaining |> select(.row_id_a, ref_date) |> filter(!is.na(ref_date)),
    b_remaining |> select(.row_id_b, ref_date) |> filter(!is.na(ref_date)), 
    by = 'ref_date'
  )
  inner_join(
    a_remaining |> select(.row_id_a, age_at_marriage) |> filter(!is.na(age_at_marriage)),
    b_remaining |> select(.row_id_b, age_group) |> filter(!is.na(age_group)), 
    by =join_by('age_at_marriage'== 'age_group')
  )
}