
library(DBI)
library(RPostgres)
library(getPass)
library(dplyr)
library(geosphere)  # for distance calculation
library(purrr)
library(raster)
library(stringr)


library(openssl)

passphrase <- charToRaw("MDB secret code phrase")

key <- sha256(passphrase)

#### 0. Connection to the database ####
# @Bedassa Set your credentials below 

dsn_database = "MDB"   #  name of your Database
dsn_hostname = "postgres02.srv.idiv.de"
dsn_port = 5432
dsn_uid = "dbfKN5Xyr1"
dsn_pwd = "z%Ri84s%$s<_8GU^"

drv <- RPostgres::Postgres()

connec <- dbConnect(drv, 
                      dbname = dsn_database,
                      host = dsn_hostname, 
                      port = dsn_port,
                      user = dsn_uid, 
                      password = dsn_pwd)

#### 1. Functions ####
identify.fuzzy.matchs = function(pattern, vector, sensitivity = 1, min =1){
  matching = data.frame(position = NA,priority = NA)[-1,]
  for(i in 0:10){
    test = agrep(pattern = pattern, x = vector, max.distance = i)
    match = 
      data.frame(
        position = ifelse(length(test)>0,
                          test,
                          0),
        priority = 1/(1+(i*sensitivity))
      ) |> 
      filter(position != 0) |>
      filter(!(position %in% matching$position))
    if(nrow(match)>0)
      matching = 
      matching |>
      add_row(
        match
      )
  }
  matching = 
    matching |> 
    mutate(match = vector[position]) |> 
   dplyr:: select(match, priority) |> 
    filter(priority >= min)
  return(matching)
}
 ###### 1. functions ####
#  update data vector entry of database

# update.database <- function(old.db, new.data) {
  
  
#   cat("\nDetails to be updated :\n")
#   print(old.db)
#   
#   
#   
#   cat("\nDetails to be checked:\n")
#   print(new.data)
#   
#   # Iterate through each field
#   for (field in names(old.db)) {
#     old_value <- as.character(old.db[[field]])
#     new_value <- as.character(new.data[[field]])
#     
#     cat(paste0("\nField: ", field, 
#                "\n  old Value: ", ifelse(is.na(old_value), "NA", old_value), 
#                "\n  new Value: ", ifelse(is.na(new_value), "NA", new_value), "\n"))
#     update <- readline(prompt = "Do you want to update this field with the suggested value? (y/n): ")
#     if (tolower(update) == "y") {
#       old.dbt[[field]] <- ifelse(is.na(new_value), old_value, old_value)
#       cat("Field updated.\n")
#     } else {
#       cat("Field remains unchanged.\n")
#     }
#   }
#   
#   return(old.db)
# }
# 
# updated.dbn <- update.database(old.db, new.data)
# 
# cat("\nUpdated Details:\n")
# print(updated_pers)

#### >> 1.0. Flags ####
create.flags = F
if(create.flags == T){
  flags.site = 
    read.csv('C:\\Users\\cbedassaregassa\\OneDrive - Universiteit Utrecht\\Documents\\MDB-dev\\0-data\\flag-combination.csv') |> 
    dplyr::select(sif_id = val, 
           sif_combination = flags) |> 
    mutate(sif_description = 'NOT DEFINED')
  
  app = sqlAppendTable(con = connec,
                       table = 'site_flags',
                       value = flags.site,
                       row.names = F)
  dbExecute(con = connec,
            statement = app)
  
  flags.loggers = 
    read.csv('C:\\Users\\cbedassaregassa\\OneDrive - Universiteit Utrecht\\Documents\\MDB-dev\\0-data\\flag-combination.csv') |> 
    dplyr::select(lgf_id = val, 
           lgf_combination = flags) |> 
    mutate(lgf_description = 'NOT DEFINED')
  
  app = sqlAppendTable(con = connec,
                       table = 'logger_flags',
                       value = flags.loggers,
                       row.names = F)
  dbExecute(con = connec,
            statement = app)
  
  flags.meta.ts = 
    read.csv('C:\\Users\\cbedassaregassa\\OneDrive - Universiteit Utrecht\\Documents\\MDB-dev\\0-data\\flag-combination.csv') |> 
    dplyr::select(mtf_id = val,
           mtf_combination = flags) |> 
    mutate(mtf_description = 'NOT DEFINED')
  
  app = sqlAppendTable(con = connec,
                       table = 'meta_ts_flags',
                       value = flags.meta.ts,
                       row.names = F)
  dbExecute(con = connec,
            statement = app)
  
  flags.clim.ts = 
    read.csv('C:\\Users\\cbedassaregassa\\OneDrive - Universiteit Utrecht\\Documents\\MDB-dev\\0-data\\flag-combination.csv') |> 
    dplyr::select(ctf_id = val, 
           ctf_combination = flags) |> 
    mutate(ctf_description = 'NOT DEFINED')
  
  app = sqlAppendTable(con = connec,
                       table = 'clim_ts_flags',
                       value = flags.clim.ts,
                       row.names = F)
  dbExecute(con = connec,
            statement = app)
}

#### >> 1.1 People ####
# pers.to.test = DATASETS$people
# people.list.db = tbl(connec, 'people') |> collect()

push.person = function(
    pers.to.test, 
    people.list.db){
  
  if(is.na(pers.to.test$ppl_coauthor_name)){
    pers.to.test$ppl_coauthor_name = paste(
      pers.to.test$ppl_firstname, 
      if(!is.na(pers.to.test$ppl_middlename_initials)){
        pers.to.test$ppl_middlename_initials
      },
      pers.to.test$ppl_lastname
    ) |> 
      str_replace_all('\\s+', ' ') # remove double spaces
  }
  
  if(!is.na(pers.to.test$ppl_orcid) & 
     length(people.list.db$ppl_orcid|>discard(is.na))>0){
    matchs.orcid = identify.fuzzy.matchs(pers.to.test$ppl_orcid,
                                         people.list.db$ppl_orcid,
                                         sensitivity = 1,
                                         min = 1)
  }else{matchs.orcid = data.frame(match = 'a',priority = 0)[-1,]}
  
  
  matchs.coauthor.name = identify.fuzzy.matchs(pers.to.test$ppl_coauthor_name, 
                                          people.list.db$ppl_coauthor_name,
                                          sensitivity = 1)
  
  matchs.lastname = identify.fuzzy.matchs(pers.to.test$ppl_lastname, 
                                          people.list.db$ppl_lastname,
                                          sensitivity = 2.5) 
  
  matchs.email = identify.fuzzy.matchs(pers.to.test$ppl_email, 
                                       people.list.db$ppl_email,
                                       sensitivity = 1) 
  
  if(length(people.list.db$ppl_second_email|>discard(is.na))>0){
    matchs.second.email = identify.fuzzy.matchs(pers.to.test$ppl_email, 
                                                people.list.db$ppl_second_email|>
                                                  discard(is.na),
                                                sensitivity = 1)
  }else{matchs.second.email = data.frame(match = 'a',priority = 0)[-1,]}
  
  if(!is.na(pers.to.test$ppl_second_email)){
    matchs.email.2 = identify.fuzzy.matchs(pers.to.test$ppl_second_email, 
                                           people.list.db$ppl_email |> 
                                             discard(is.na),
                                           sensitivity = 1) 
    matchs.email = matchs.email |>
      add_row(matchs.email.2)
    
    if(length(people.list.db$ppl_second_email|>discard(is.na))>0){
      matchs.second.email.2 = identify.fuzzy.matchs(pers.to.test$ppl_second_email, 
                                                    people.list.db$ppl_second_email |> 
                                                      discard(is.na),
                                                    sensitivity = 1)
      matchs.second.email = matchs.second.email |>
        add_row(matchs.second.email.2)
    } 
  }
  
  m = 
    right_join(people.list.db, 
               matchs.orcid, 
               by = c('ppl_orcid' = 'match')) |>
    add_row(
      right_join(people.list.db,
                 matchs.coauthor.name,
                 by = c('ppl_coauthor_name' = 'match'))) |>
    add_row(
      right_join(people.list.db,
                 matchs.lastname, 
                 by = c('ppl_lastname' = 'match'))) |>
    add_row(
      right_join(people.list.db,
                 matchs.email, 
                 by = c('ppl_email' = 'match'))) |>
    add_row(
      right_join(people.list.db,
                 matchs.second.email, 
                 by = c('ppl_second_email' = 'match'))) |>
    relocate(priority, .before = ppl_id) |> 
    arrange(desc(priority)) |> 
    distinct(ppl_id, .keep_all = T)
  
  if(nrow(m)>0){
    cat('There is/are match(es)\n\nPerson to add: \n')
    print.data.frame(pers.to.test |> data.frame(), row.names = F)
    cat("\nMatch(es) in the database:\n")
    print.data.frame(m |> data.frame(), row.names = F)
    cat('\n(Note:\nmatches are order by priority. 1 = full match -> 0.1 = low match')
  }else{
    cat('There is no match in the database, a new entry will be created\n')
    app = sqlAppendTable(con = connec,
                         table = 'people',
                         value = pers.to.test,
                         row.names = F)
    dbExecute(con = connec,
              statement = app)
    
    db.people.id = 
      tbl(connec, 'people') |>
      dplyr::select(ppl_id) |>
      collect() |>
      max()
    cat('The new entry was added to the database')
    return(
      pers.to.test |>
        mutate(ppl_id = db.people.id) |>
        relocate(ppl_id, .before = ppl_firstname)
    )
  }
  
  confirm.1 = 'n'
  while(confirm.1 != 'y'){
    action = 
      readline('What do you like to do? 
0: add to the database new entry
1: update a database entry
2: use a database entry')
    if(action %in% paste0(0:2)){
      cat(paste0("You will ", 
                 if(action == '0'){"add a new entry to the database"
                 }else if(action == '1'){'update the database entry'
                 }else if(action == '2'){'use the database entry'}
      ))
      confirm.1 = readline('Confirm your choice (y/n): \n')
    }else{
      cat('CHOICE NOT CONFORM')
    }
    }
    if(action == '0'){
      app = sqlAppendTable(con = connec,
                           table = 'people',
                           value = pers.to.test,
                           row.names = F)
      dbExecute(con = connec,
                statement = app)
      
      db.people.id = 
        tbl(connec, 'people') |>
        dplyr::select(ppl_id) |>
        collect() |>
        max()
      
      cat('The new entry was added to the database')
    }else{
      id.valid = F
      while(id.valid == F) {
        db.people.id = 
          readline(paste0('Which database entry do you like to ',
                          if(action == '1'){'update? '}else{'use? '},
                          '\nentrer the ppl_id from the database'))
        if(db.people.id %in% m$ppl_id){
          cat(paste0("You will use the ppl_id: ", db.people.id))
          confirm.2 = readline('Confirm your choice (y/n): \n')
          if(confirm.2 == 'y'){id.valid = T}
        }else{cat('CHOICE NOT CONFORM')}
      }
      if(action == 1){
        
        cat("Please run the update.database function and use the update.people function!")
      }
    }
  return(
    pers.to.test |>
      mutate(ppl_id = db.people.id) |>
      relocate(ppl_id, .before = ppl_firstname)
  )
}

push.people = 
  function(people.df){
    added =
      map_df(
      .x = 1:nrow(people.df),
      .f = ~push.person(
        pers.to.test = people.df[.x,],
        people.list.db = 
          tbl(connec, 'people') |> 
          collect()
      )
    ) 
    return(added)
  }

# people_added = push.people(people.df = DATASETS$people)

#### >> 1.2. Locations ####
# loc.to.test = DATASETS$location
# loc.list.db =
#   tbl(connec, 'locations') |>
#   collect()

push.loc = function(
    loc.to.test, 
    loc.list.db){
  
  m = loc.list.db[
    paste0(
    round(as.numeric(loc.list.db$loc_long),4),'_',
    round(as.numeric(loc.list.db$loc_lat),4)) ==
      paste0(
        round(as.numeric(loc.to.test$loc_long),4),'_',
        round(as.numeric(loc.to.test$loc_lat),4))
      ,] |> 
    mutate(priority = 1) |>
    relocate(priority, .before = loc_long)
  
  if(nrow(m)>0){
    cat('There is/are match(es)\n\nlocations to add: \n')
    print.data.frame(loc.to.test |> data.frame(), row.names = F)
    cat("\nMatch(es) in the database:\n")
    print.data.frame(m |> data.frame(), row.names = F)
    cat('\n(Note:\nmatches are order by priority. 1 = full match -> 0.1 = low match')
  }else{
    cat('There is no match in the database, a new entry will be created\n')
    app = sqlAppendTable(con = connec,
                         table = 'locations',
                         value = loc.to.test,
                         row.names = F)
    dbExecute(con = connec,
              statement = app)
    
    cat('The new entry was added to the database')
    return(
      loc.to.test
    )
  }
  
  confirm.1 = 'n'
  while(confirm.1 != 'y'){
    action = 
      readline('What do you like to do? 
1: update a database entry
2: use a database entry')
    if(action %in% paste0(1:2)){
      cat(paste0("You will ", 
                 if(action == '1'){'update the database entry'
                 }else if(action == '2'){'use the database entry'}
      ))
      confirm.1 = readline('Confirm your choice (y/n): \n')
    }else{
      cat('CHOICE NOT CONFORM')
    }
  }
    id.valid = F
    if(action == 1){
      
      cat("Please prepare the updated vector and use the update.people function!")
    }
  return(
    loc.to.test
  )
}

push.locations = 
  function(location.df){
    added =
      map_df(
        .x = 1:nrow(location.df),
        .f = ~push.loc(
          loc.to.test = location.df[.x,],
          loc.list.db = 
            tbl(connec, 'locations') |> 
            collect()
        )
      ) 
    return(added)
  }

# added.locations = push.locations(location.df = DATASETS$location)

#### >> 1.3. Experiments ####
# exp.to.test = DATASETS$experiments
# exp.list.db =
#   tbl(connec, 'experiments') |>
#   collect()

push.exp = function(
    exp.to.test, 
    exp.list.db){
  
  matchs.exp.name = identify.fuzzy.matchs(exp.to.test$exp_name, 
                                               exp.list.db$exp_name,
                                               sensitivity = 1)
  
  if(!is.na(exp.to.test$exp_doi) & 
     length(exp.list.db$exp_doi|>discard(is.na))>0){
    matchs.doi = identify.fuzzy.matchs(exp.to.test$exp_doi,
                                         exp.list.db$exp_doi,
                                         sensitivity = 1,
                                         min = 1)
  }else{matchs.doi = data.frame(match = 'a',priority = 0)[-1,]}
  
  m = 
    right_join(exp.list.db, 
               matchs.exp.name, 
               by = c('exp_name' = 'match')) |>
    add_row(
      right_join(exp.list.db,
                 matchs.doi,
                 by = c('exp_doi' = 'match'))) |>
    relocate(priority, .before = exp_id) |> 
    arrange(desc(priority)) |> 
    distinct(exp_id, .keep_all = T)
  
  if(nrow(m)>0){
    cat('There is/are match(es)\n\nExperiments to add: \n')
    print.data.frame(exp.to.test |> data.frame(), row.names = F)
    cat("\nMatch(es) in the database:\n")
    print.data.frame(m |> data.frame(), row.names = F)
    cat('\n(Note:\nmatches are order by priority. 1 = full match -> 0.1 = low match')
  }else{
    cat('There is no match in the database, a new entry will be created\n')
    app = sqlAppendTable(con = connec,
                         table = 'experiments',
                         value = exp.to.test,
                         row.names = F)
    dbExecute(con = connec,
              statement = app)
    
    db.exp.id = 
      tbl(connec, 'experiments') |>
      dplyr::select(exp_id) |>
      collect() |>
      max()
    cat('The new entry was added to the database')
    return(
      exp.to.test |>
        mutate(exp_id = db.exp.id) |>
        relocate(exp_id, .before = exp_name)
    )
  }
  
  confirm.1 = 'n'
  while(confirm.1 != 'y'){
    action = 
      readline('What do you like to do? 
0: add to the database new entry
1: update a database entry
2: use a database entry')
    if(action %in% paste0(0:2)){
      cat(paste0("You will ", 
                 if(action == '0'){"add a new entry to the database"
                 }else if(action == '1'){'update the database entry'
                 }else if(action == '2'){'use the database entry'}
      ))
      confirm.1 = readline('Confirm your choice (y/n): \n')
    }else{
      cat('CHOICE NOT CONFORM')
    }
  }
  if(action == '0'){
    app = sqlAppendTable(con = connec,
                         table = 'experiments',
                         value = exp.to.test,
                         row.names = F)
    dbExecute(con = connec,
              statement = app)
    
    db.exp.id = 
      tbl(connec, 'experiments') |>
      dplyr::select(exp_id) |>
      collect() |>
      max()
    
    cat('The new entry was added to the database')
  }else{
    id.valid = F
    while(id.valid == F) {
      db.exp.id = 
        readline(paste0('Which database entry do you like to ',
                        if(action == '1'){'update? '}else{'use? '},
                        '\nentrer the exp_id from the database'))
      if(db.exp.id %in% m$exp_id){
        cat(paste0("You will use the exp_id: ", db.exp.id))
        confirm.2 = readline('Confirm your choice (y/n): \n')
        if(confirm.2 == 'y'){id.valid = T}
      }else{cat('CHOICE NOT CONFORM')}
    }
    if(action == 1){
      cat("Please prepare the updated vector and use the update.people function!")
    }
  }
  return(
    exp.to.test |>
      mutate(exp_id = db.exp.id) |>
      relocate(exp_id, .before = exp_name)
  )
}

push.experiments = 
  function(experiment.df){
    added =
      map_df(
        .x = 1:nrow(experiment.df),
        .f = ~push.exp(
          exp.to.test = experiment.df[.x,],
          exp.list.db = 
            tbl(connec, 'experiments') |> 
            collect()
        )
      ) 
    return(added)
  }

# experiments_added = push.experiments(experiment.df = exp.to.test)

#### >> 1.4 Sites ####
# site.to.test = DATASETS$sites
# site.list.db = tbl(connec, 'sites') |> collect()

push.site = function(
    site.to.test, 
    site.list.db){
  
  site.to.test$exp_id = 
    experiments_added$exp_id[experiments_added$exp_name == site.to.test$exp_id] |>
    as.integer()
  
  site.list.db =
    site.list.db |>
    mutate(key = paste0('(',round(loc_long,4), ')-(', round(loc_lat,4),')'))
  
  site.to.test =
    site.to.test |> 
    mutate(key = paste0('(',round(loc_long,4), ')-(', round(loc_lat,4),')'))
  
  matchs.locations = site.list.db |> 
    filter(key %in% site.to.test$key)
  
  matchs.name = 
    identify.fuzzy.matchs(site.to.test$site_owner_id,
                          site.list.db$site_owner_id, 
                          sensitivity = 1)
  
  m = 
    matchs.locations |>
        mutate(priority = .99) |> 
    add_row(
      right_join(site.list.db,
                 matchs.name, 
                 by = c('site_owner_id' = 'match'))) |> 
    relocate(priority, .before = site_id) |> 
    dplyr::select(-key) |> 
    arrange(desc(priority)) |> 
    distinct(site_id, .keep_all = T)
  
  
  if(nrow(m)>0){
    cat('There is/are match(es)\n\nSites to add: \n')
    print.data.frame(site.to.test |> data.frame(), row.names = F)
    cat("\nMatch(es) in the database:\n")
    print.data.frame(m |> data.frame(), row.names = F)
    cat('\n(Note:\nmatches are order by priority. 1 = full match -> 0.1 = low match')
  }else{
    cat('There is no match in the database, a new entry will be created\n')
    app = sqlAppendTable(con = connec,
                         table = 'sites',
                         value = site.to.test |> dplyr::select(-key),
                         row.names = F)
    dbExecute(con = connec,
              statement = app)
    
    db.site.id = 
      tbl(connec, 'sites') |>
      dplyr::select(site_id) |>
      collect() |>
      max()
    cat('The new entry was added to the database')
    return(
      site.to.test |>
       # mutate(site_id = db.site.id) 
      mutate(site_id = as.integer(db.site.id))|>
        relocate(site_id, .before = exp_id) |> 
        dplyr::select(-key)
    )
  }
  
  confirm.1 = 'n'
  while(confirm.1 != 'y'){
    action = 
      readline('What do you like to do? 
0: add to the database new entry
1: update a database entry
2: use a database entry')
    if(action %in% paste0(0:2)){
      cat(paste0("You will ", 
                 if(action == '0'){"add a new entry to the database"
                 }else if(action == '1'){'update the database entry'
                 }else if(action == '2'){'use the database entry'}
      ))
      confirm.1 = readline('Confirm your choice (y/n): \n')
    }else{
      cat('CHOICE NOT CONFORM')
    }
  }
  if(action == '0'){
    app = sqlAppendTable(con = connec,
                         table = 'sites',
                         value = site.to.test |> dplyr::select(-key),
                         row.names = F)
    dbExecute(con = connec,
              statement = app)
    
    db.site.id = 
      tbl(connec, 'sites') |>
      dplyr::select(site_id) |>
      collect() |>
      max()
    
    cat('The new entry was added to the database')
  }else{
    id.valid = F
    while(id.valid == F) {
      db.site.id = 
        readline(paste0('Which database entry do you like to ',
                        if(action == '1'){'update? '}else{'use? '},
                        '\nentrer the site_id from the database'))
      if(db.site.id %in% m$site_id){
        cat(paste0("You will use the site_id: ", db.site.id))
        confirm.2 = readline('Confirm your choice (y/n): \n')
        if(confirm.2 == 'y'){id.valid = T}
      }else{cat('CHOICE NOT CONFORM')}
    }
    if(action == 1){
      cat("Please prepare the updated vector and use the update.people function!")
    }
  }
  return(
    site.to.test |>
     # mutate(site_id = db.site.id) 
    mutate(site_id = as.integer(db.site.id))|>
      relocate(site_id, .before = exp_id) |> 
      dplyr::select(-key)
  )
}

push.sites = 
  function(site.df){
    added =
      map_df(
        .x = 1:nrow(site.df),
        .f = ~push.site(
          site.to.test = site.df[.x,],
          site.list.db = 
            tbl(connec, 'sites') |> 
            collect()
        )
      ) 
    return(added)
  }

# sites_added = push.sites(site.to.test)

#### >> 1.5 Loggers ####
# logger.to.test = DATASETS$loggers
# logger.list.db =
#   tbl(connec, 'loggers') |>
#   collect()

push.logger = function(
    logger.to.test, 
    logger.list.db){
  
  matchs.logger.owner.id = 
    identify.fuzzy.matchs(logger.to.test$log_owner_id, 
                                          logger.list.db$log_owner_id,
                                          sensitivity = 1)
  
  if(!is.na(logger.to.test$log_serial_number) & 
     length(logger.to.test$log_serial_number|>discard(is.na))>0){
    matchs.serial.number = identify.fuzzy.matchs(logger.to.test$log_serial_number,
                                                 logger.list.db$log_serial_number,
                                       sensitivity = 1,
                                       min = 1)
  }else{matchs.serial.number = data.frame(match = 'a', priority = 0)[-1,]}
  
  m = 
    right_join(logger.list.db, 
               matchs.logger.owner.id, 
               by = c('log_owner_id' = 'match')) |>
    add_row(
      right_join(logger.list.db,
                 matchs.serial.number,
                 by = c('log_serial_number' = 'match'))) |>
    relocate(priority, .before = log_id) |> 
    arrange(desc(priority)) |> 
    distinct(log_id, .keep_all = T)
  
  if(nrow(m)>0){
    cat('There is/are match(es)\n\nLoggers to add: \n')
    print.data.frame(logger.to.test |> data.frame(), row.names = F)
    cat("\nMatch(es) in the database:\n")
    print.data.frame(m |> data.frame(), row.names = F)
    cat('\n(Note:\nmatches are order by priority. 1 = full match -> 0.1 = low match')
  }else{
    cat('There is no match in the database, a new entry will be created\n')
    app = sqlAppendTable(con = connec,
                         table = 'loggers',
                         value = logger.to.test,
                         row.names = F)
    dbExecute(con = connec,
              statement = app)
    
    db.log.id = 
      tbl(connec, 'loggers') |>
      dplyr::select(log_id) |>
      collect() |>
      max()
    cat('The new entry was added to the database')
    return(
      logger.to.test |>
        mutate(log_id = db.log.id) |>
        relocate(log_id, .before = lgf_id)
    )
  }
  
  confirm.1 = 'n'
  while(confirm.1 != 'y'){
    action = 
      readline('What do you like to do? 
0: add to the database new entry
1: update a database entry
2: use a database entry')
    if(action %in% paste0(0:2)){
      cat(paste0("You will ", 
                 if(action == '0'){"add a new entry to the database"
                 }else if(action == '1'){'update the database entry'
                 }else if(action == '2'){'use the database entry'}
      ))
      confirm.1 = readline('Confirm your choice (y/n): \n')
    }else{
      cat('CHOICE NOT CONFORM')
    }
  }
  if(action == '0'){
    app = sqlAppendTable(con = connec,
                         table = 'loggers',
                         value = logger.to.test,
                         row.names = F)
    dbExecute(con = connec,
              statement = app)
    
    db.logger.id = 
      tbl(connec, 'loggers') |>
      dplyr::select(log_id) |>
      collect() |>
      max()
    
    cat('The new entry was added to the database')
  }else{
    id.valid = F
    while(id.valid == F) {
      db.logger.id = 
        readline(paste0('Which database entry do you like to ',
                        if(action == '1'){'update? '}else{'use? '},
                        '\nentrer the log_id from the database'))
      if(db.logger.id %in% m$log_id){
        cat(paste0("You will use the log_id: ", db.logger.id))
        confirm.2 = readline('Confirm your choice (y/n): \n')
        if(confirm.2 == 'y'){id.valid = T}
      }else{cat('CHOICE NOT CONFORM')}
    }
    if(action == 1){
      cat("Please prepare the updated vector and use the update function!")
    }
  }
  return(
    logger.to.test |>
      mutate(log_id = db.logger.id) |>
      relocate(log_id, .before = lgf_id)
  )
}


push.loggers = 
  function(logger.df){
    added =
      map_df(
        .x = 1:nrow(logger.df),
        .f = ~push.logger(
          logger.to.test = logger.df[.x,],
          logger.list.db = 
            tbl(connec, 'loggers') |> 
            collect()
        )
      ) 
    return(added)
  }

# loggers_added = push.loggers(logger.df = logger.to.test)

#### >> 1.6 Meta_ts ####
# meta.ts.to.test = DATASETS$meta_ts
# meta.ts.list.db = tbl(connec, 'meta_ts') |> collect()

push.meta.ts = function(
    meta.ts.to.test,
    meta.ts.list.db){
  
  print("=== DEBUG START ===")
  print(meta.ts.to.test$site_id)
  print(sites_added$site_id[sites_added$site_owner_id == meta.ts.to.test$site_id])
  
  print(meta.ts.to.test$log_id)
  print(loggers_added$log_id[loggers_added$log_owner_id == meta.ts.to.test$log_id])
  print("=== DEBUG END ===")
  
  cat("DEBUG: creating new entry at index", i, "\n")
  
  new_entry <- tryCatch({
    # whatever your code does (e.g. tibble creation or db insert)
  }, error = function(e) {
    cat("ERROR during new entry creation:", conditionMessage(e), "\n")
    NULL
  })
  
  if (is.null(new_entry)) {
    cat("Returning empty tibble at index", i, "\n")
    new_entry <- tibble::tibble()
  }
  
  

  meta.ts.to.test$site_id =
    sites_added$site_id[sites_added$site_owner_id == meta.ts.to.test$site_id] |>
    as.integer()

  meta.ts.to.test$log_id =
    loggers_added$log_id[loggers_added$log_owner_id == meta.ts.to.test$log_id] |>
    as.integer()

  # Controls
  matchs.name =
    identify.fuzzy.matchs(meta.ts.to.test$mts_owner_id,
                          meta.ts.list.db$mts_owner_id,
                          sensitivity = 1)

  m =
    right_join(meta.ts.list.db,
                 matchs.name,
                 by = c('mts_owner_id' = 'match')) |>
    relocate(priority, .before = mts_id) |>
    arrange(desc(priority)) |>
    distinct(mts_id, .keep_all = T)


  if(nrow(m)>0){
    cat('There is/are match(es)\n\nmeta.ts to add: \n')
    print.data.frame(meta.ts.to.test |> data.frame(), row.names = F)
    cat("\nMatch(es) in the database:\n")
    print.data.frame(m |> data.frame(), row.names = F)
    cat('\n(Note:\nmatches are order by priority. 1 = full match -> 0.1 = low match')
  }else{
    cat('There is no match in the database, a new entry will be created\n')
    app = sqlAppendTable(con = connec,
                         table = 'meta_ts',
                         value = meta.ts.to.test,
                         row.names = F)
    dbExecute(con = connec,
              statement = app)

    db.meta.ts.id =
      tbl(connec, 'meta_ts') |>
      dplyr::select(mts_id) |>
      collect() |>
      max()

    cat('The new entry was added to the database')
    return(
      meta.ts.to.test |>
        mutate(mts_id = db.meta.ts.id) |>
        relocate(mts_id, .before = site_id)
    )
  }

  confirm.1 = 'n'
  while(confirm.1 != 'y'){
    action =
      readline('What do you like to do?
0: add to the database new entry
1: update a database entry
2: use a database entry')
    if(action %in% paste0(0:2)){
      cat(paste0("You will ",
                 if(action == '0'){"add a new entry to the database"
                 }else if(action == '1'){'update the database entry'
                 }else if(action == '2'){'use the database entry'}
      ))
      confirm.1 = readline('Confirm your choice (y/n): \n')
    }else{
      cat('CHOICE NOT CONFORM')
    }
  }
  if(action == '0'){
    app = sqlAppendTable(con = connec,
                         table = 'meta_ts',
                         value = meta.ts.to.test,
                         row.names = F)
    dbExecute(con = connec,
              statement = app)

    db.meta.ts.id =
      tbl(connec, 'meta_ts') |>
      dplyr::select(mts_id) |>
      collect() |>
      max()

    cat('The new entry was added to the database')
  }else{
    id.valid = F
    while(id.valid == F) {
      db.meta.ts.id =
        readline(paste0('Which database entry do you like to ',
                        if(action == '1'){'update? '}else{'use? '},
                        '\nentrer the meta.ts_id from the database'))
      if(db.meta.ts.id %in% m$mts_id){
        cat(paste0("You will use the meta.ts_id: ", db.meta.ts.id))
        confirm.2 = readline('Confirm your choice (y/n): \n')
        if(confirm.2 == 'y'){id.valid = T}
      }else{cat('CHOICE NOT CONFORM')}
    }
    if(action == 1){
      cat("Please prepare the updated vector and use the update.people function!")
    }
  }
  return(
    meta.ts.to.test |>
      mutate(mts_id = as.numeric(db.meta.ts.id)) |>
      relocate(mts_id, .before = site_id)
  )
}

push.meta.ts.s =
  function(meta.ts.df){
    added =
      map_df(
        .x = 1:nrow(meta.ts.df),
        .f = ~{
          print(.x)
          push.meta.ts(
          meta.ts.to.test = meta.ts.df[.x,],
          meta.ts.list.db =
            tbl(connec, 'meta_ts') |>
            collect()
          )}
        )
    return(added)
  }

push.meta.ts.s <- function(meta.ts.df) {
  added <- purrr::map_df(
    .x = 1:nrow(meta.ts.df),
    .f = ~{
      message("\n--- Processing row: ", .x, " ---")
      print(meta.ts.df[.x, ])

      # Try safely, catch errors
      tryCatch(
        {
          push.meta.ts(
            meta.ts.to.test = meta.ts.df[.x, ],
            meta.ts.list.db = tbl(connec, "meta_ts") |> collect()
          )
        },
        error = function(e) {
          message(" Error at row ", .x, ": ", conditionMessage(e))
          # Return NA row so map_df doesn't fail
          return(tibble::tibble(error_row = .x, error_msg = conditionMessage(e)))
        }
      )
    }
  )
  return(added)
}



# helper: fuzzy compare multiple columns
identify.fuzzy.multi <- function(new_row, db_df, cols, threshold = 1) {
  require(stringdist)
  
  # for each db row, compute similarity across columns
  sim_scores <- apply(db_df[cols], 1, function(db_row) {
    sims <- mapply(function(a, b) {
      stringdist::stringsim(a, b, method = "jw")  # Jaro-Winkler
    }, as.character(new_row[cols]), as.character(db_row))
    mean(sims, na.rm = TRUE)  # average similarity across cols
  })
  
  matches <- db_df %>%
    mutate(similarity = sim_scores) %>%
    filter(similarity >= threshold) %>%
    arrange(desc(similarity))
  
  return(matches)
}



push.meta.ts_multi_column = function(
    meta.ts.to.test, 
    meta.ts.list.db){
  
  # Map site_id safely
  site_match <- sites_added %>%
    filter(site_owner_id == meta.ts.to.test$site_id)
  
  if(nrow(site_match) == 1){
    meta.ts.to.test$site_id <- site_match$site_id
  } else if(nrow(site_match) == 0){
    warning("No matching site found for site_owner_id")
    meta.ts.to.test$site_id <- NA_integer_
  } else {
    warning("Multiple matching sites found, taking the first one")
    meta.ts.to.test$site_id <- site_match$site_id[1]
  }
  
  # Map log_id safely including log_brand
  # log_match <- loggers_added %>%
  #   filter(log_owner_id == meta.ts.to.test$log_id & 
  #            log_brand == meta.ts.to.test$mts_log_brand)
  log_match <- loggers_added %>%
    filter(log_owner_id == meta.ts.to.test$log_id)
  
  if(nrow(log_match) == 1){
    meta.ts.to.test$log_id <- log_match$log_id
  } else if(nrow(log_match) == 0){
    warning("No matching logger found for log_owner_id and log_brand")
    meta.ts.to.test$log_id <- NA_integer_
  } else {
    warning("Multiple matching loggers found, taking the first one")
    meta.ts.to.test$log_id <- log_match$log_id[1]
  }
  
  
  
  # Controls
  matchs.name = identify.fuzzy.multi(
    new_row = meta.ts.to.test,      # pass the whole row (data.frame of 1 row)
    db_df   = meta.ts.list.db,      # pass the full DB table
    cols    = c("mts_owner_id", "mts_sensor_height"),
    threshold = 0.99
  )
  
  m = matchs.name %>%
    arrange(desc(similarity)) %>%
    distinct(mts_id, .keep_all = TRUE)
  
  
  if(nrow(m)>0){
    cat('There is/are match(es)\n\nmeta.ts to add: \n')
    print.data.frame(meta.ts.to.test |> data.frame(), row.names = F)
    cat("\nMatch(es) in the database:\n")
    print.data.frame(m |> data.frame(), row.names = F)
    cat('\n(Note:\nmatches are order by priority. 1 = full match -> 0.1 = low match')
  }else{
    cat('There is no match in the database, a new entry will be created\n')
    app = sqlAppendTable(
      con = connec,
      table = "meta_ts",
      value = meta.ts.to.test,   # no mts_id in dataset, so no need to drop
      row.names = FALSE
    )
    dbExecute(con = connec, statement = app)
    
    
    db.meta.ts.id = 
      tbl(connec, 'meta_ts') |>
      dplyr::select(mts_id) |>
      collect() |>
      max()
    
    cat('The new entry was added to the database')
    return(
      meta.ts.to.test |>
        mutate(mts_id = db.meta.ts.id) |>
        relocate(mts_id, .before = site_id)
    )
  }
  
  confirm.1 = 'n'
  while(confirm.1 != 'y'){
    action = 
      readline('What do you like to do? 
0: add to the database new entry
1: update a database entry
2: use a database entry')
    if(action %in% paste0(0:2)){
      cat(paste0("You will ", 
                 if(action == '0'){"add a new entry to the database"
                 }else if(action == '1'){'update the database entry'
                 }else if(action == '2'){'use the database entry'}
      ))
      confirm.1 = readline('Confirm your choice (y/n): \n')
    }else{
      cat('CHOICE NOT CONFORM')
    }
  }
  if(action == '0'){
    app = sqlAppendTable(
      con = connec,
      table = "meta_ts",
      value = meta.ts.to.test,   # no mts_id in dataset, so no need to drop
      row.names = FALSE
    )
    dbExecute(con = connec, statement = app)
    
    
    
    db.meta.ts.id = 
      tbl(connec, 'meta_ts') |>
      dplyr::select(mts_id) |>
      collect() |>
      max()
    
    cat('The new entry was added to the database')
  }else{
    id.valid = F
    while(id.valid == F) {
      db.meta.ts.id = 
        readline(paste0('Which database entry do you like to ',
                        if(action == '1'){'update? '}else{'use? '},
                        '\nentrer the meta.ts_id from the database'))
      if(db.meta.ts.id %in% m$mts_id){
        cat(paste0("You will use the meta.ts_id: ", db.meta.ts.id))
        confirm.2 = readline('Confirm your choice (y/n): \n')
        if(confirm.2 == 'y'){id.valid = T}
      }else{cat('CHOICE NOT CONFORM')}
    }
    if(action == 1){
      cat("Please prepare the updated vector and use the update.people function!")
    }
  }
  return(
    meta.ts.to.test |>
      mutate(mts_id = as.numeric(db.meta.ts.id)) |>
      relocate(mts_id, .before = site_id)
  )
}

push.meta.ts_multi_column = 
  function(meta.ts.df){
    added =
      map_df(
        .x = 1:nrow(meta.ts.df),
        .f = ~{
          print(.x)
          push.meta.ts_multi_column(
            meta.ts.to.test = meta.ts.df[.x,],
            meta.ts.list.db = 
              tbl(connec, 'meta_ts') |> 
              collect()
          )}
      ) 
    return(added)
  }

# meta_ts_added = push.meta.ts.s(meta.ts.to.test)

#### >> 1.7 clim_timeseries ####
# no control needed
# clim.ts.to.test = DATASETS$clim_ts
# clim.ts.list.db = tbl(connec, 'clim_ts') |> collect()

push.clim.ts = function(
    clim.ts.to.push, 
    clim.ts.list.db){
  
  action = 
    readline('Do you like to push the dataset? (y/n): \n')
  if(action == 'y'){
    
    for(i in 1:nrow(clim.ts.to.push)){
      clim.ts.to.test = clim.ts.to.push[i,]
      clim.ts.to.test$mts_id = tbl(connec, 'meta_ts') |> pull('mts_id') |> unique() |> sample(1)
      clim.ts.to.test = clim.ts.to.test |> select(mts_id , ctf_id ,
                                                  cts_timestamp_utc = cts_timestamp,
                                                  cts_value , cts_sensor_id , 
                                                  cts_bexis_id, cts_update)
      # clim.ts.to.test$mts_id[i] = 
      #   meta_ts_added$mts_id[meta_ts_added$mts_owner_id == clim.ts.to.test$mts_id[i]] |>
      #   as.integer()
      
      app = sqlAppendTable(con = connec,
                           table = 'clim_ts',
                           value = clim.ts.to.test,
                           row.names = F)
      dbExecute(con = connec,
                statement = app)
    }
    cat("Your data have been pushed to the database!")
  }else if(action == 'n'){
    cat("The data will not be updated!")
  }else{
    cat("CHOICE NOT CONFORM")
  }
}


push.clim.ts.bulk <- function(clim.ts.to.push, connec) {
  
  action <- readline('Do you like to push the dataset? (y/n): \n')
  if(action != 'y') {
    cat("The data will not be updated!\n")
    return(NULL)
  }
  
  clim.ts.to.push <- as_tibble(clim.ts.to.push)
  
  # 1. Load meta_ts mapping from DB
  meta_ts_db <- tbl(connec, "meta_ts") %>%
    collect() %>%
    dplyr::select(mts_id, mts_owner_id)
  
  # 2. Check mapping: cts_sensor_id (clim_ts) must exist in mts_owner_id (meta_ts)
  unmatched_sensors <- setdiff(unique(clim.ts.to.push$cts_sensor_id), unique(meta_ts_db$mts_owner_id))
  
  if(length(unmatched_sensors) > 0) {
    cat("The following sensors in clim_ts do not exist in meta_ts:\n")
    print(unmatched_sensors)
    stop("Sensor mismatch detected. Please update meta_ts before pushing clim_ts.")
  } else {
    cat("All sensors in clim_ts have a matching mts_owner_id in meta_ts.\n")
  }
  
  # 3. Join clim_ts with meta_ts to get correct mts_id
  clim.ts.to.push <- clim.ts.to.push %>%
    left_join(meta_ts_db, by = c("cts_sensor_id" = "mts_owner_id"))
  
  # 4. Rename and select columns to match DB schema
  clim.ts.to.push <- clim.ts.to.push %>%
    rename(cts_timestamp_utc = cts_timestamp) %>%
    dplyr::select(mts_id, ctf_id, cts_timestamp_utc, cts_value, cts_sensor_id, cts_bexis_id, cts_update)
  
  # 5. Check for duplicates before inserting
  db_existing <- tbl(connec, "clim_ts") %>%
    dplyr::select(mts_id, cts_timestamp_utc, cts_value) %>%
    collect()
  
  # Convert timestamp formats to the same type (Date)
  db_existing <- db_existing %>%
    mutate(cts_timestamp_utc = (cts_timestamp_utc))
  
  clim.ts.to.push <- clim.ts.to.push %>%
    mutate(cts_timestamp_utc = (cts_timestamp_utc))
  
  new_rows <- clim.ts.to.push %>%
    anti_join(db_existing, by = c("mts_id", "cts_timestamp_utc", "cts_value"))
  
  
  if(nrow(new_rows) == 0) {
    cat("No new rows to insert. All data already exist in clim_ts.\n")
    return(NULL)
  }
  
  # 6. Bulk insert new rows
  app <- sqlAppendTable(
    con = connec,
    table = 'clim_ts',
    value = new_rows,
    row.names = FALSE
  )
  
  dbExecute(con = connec, statement = app)
  
  cat(" Successfully pushed", nrow(new_rows), "new rows to clim_ts!\n")
}



# clim_ts_added = push.clim.ts(clim.ts.to.test)

# meta_ts_people
# vegetation_survey
# survey_people
# species_composition
# species

#### 2. Pushing the dataset ####
data.path = '1-data/bexis_download/'
source("C:\\Users\\cbedassaregassa\\OneDrive - Universiteit Utrecht\\Documents\\MDB-dev\\4-format-SQL\\4-data-formating for SQL.R")

data.path = "C:\\Bedassa\\SoilTemp_Processed\\MDB-dev\\0-data\\bexis_download\\"

listing.bexis = read.csv(paste0(data.path, 'listing-bexis.csv'))
list.files = list.files(data.path)
list.zip.files = list.files[grep('BEXIS.zip', list.files)]

listing.bexis<-listing.bexis[5:13,]


## fill altitude if missing from from DEM

dem <- raster("C:\\Users\\cbedassaregassa\\OneDrive - Universiteit Antwerpen\\SoilTemp\\SoilTemp_Database\\GDEM-10km-colorized.tif")
coords <- xyFromCell(dem, 1:ncell(dem))
elevation <- raster::extract(dem, coords)
# Combine coordinates and elevation into a data frame
dem_data <- data.frame(loc_long = coords[, 1], loc_lat = coords[, 2], loc_alt = elevation)

# Function to get nearest dem_data altitude for a single point
get_nearest_alt <- function(lon, lat, dem_df) {
  # Compute distances from the point to all DEM points
  dists <- distHaversine(matrix(c(lon, lat), ncol = 2),
                         matrix(c(dem_df$loc_long, dem_df$loc_lat), ncol = 2))
  # Return the altitude of the nearest DEM point
  dem_df$loc_alt[which.min(dists)]
}


i <-2# dataset index


bexis_id <- as.integer(str_extract(list.zip.files[i], "\\d+"))
bexis_id
list.zip.files[i]

DATASETS = 
  formate.dataset.to.sql(i=i, 
                         list.zip.files, 
                         listing.bexis, data.path) # Function from 2-4-1-3

any(duplicated(DATASETS$meta_ts$mts_owner_id)) ## should be FALSE


unique(DATASETS$sites$site_owner_id)
unique(DATASETS$meta_ts$site_id)
str(DATASETS$meta_ts$log_id) # 

# Collect all BEXIS IDs from relevant tables

experiment <- dplyr::tbl(connec, "experiments")
location <- dplyr::tbl(connec, "locations")
loggers <- dplyr::tbl(connec, "loggers")
meta_ts <- dplyr::tbl(connec, "meta_ts")
clim_ts <- dplyr::tbl(connec, "clim_ts")
sites <- dplyr::tbl(connec, "sites")
people <- dplyr::tbl(connec, "people")

people_ids     <- (people %>% collect())$ppl_bexis_id
experiment_ids <- (experiment %>% collect())$exp_bexis_id
experiment_ids <- as.integer(experiment_ids)
log_ids        <- (loggers %>% collect())$log_bexis_id
#cts_ids        <- (clim_ts %>% collect())$cts_bexis_id
sites_ids      <- (sites %>% collect())$site_bexis_id
meta_ids      <- (meta_ts %>% collect())$mts_bexis_id

# Combine all IDs into one vector
all_ids <- c(ppl =unique(people_ids),exp= unique(experiment_ids), log=unique(log_ids), sites=unique(sites_ids), meta = unique(meta_ids)) 
data.frame(id = all_ids)

# Check if the bexis_id is already present
if(bexis_id %in% all_ids){
  message("Dataset with BEXIS ID ", bexis_id, " is already in the database.")
} else {
  message("Dataset with BEXIS ID ", bexis_id, " is NOT yet in the database and can be pushed.")
}

# Create a flag column: 2 if loc_alt is NA, 0 otherwise
#DATASETS$location$flag <- ifelse(is.na(DATASETS$location$loc_alt), 2, 0)

# Check if there is duplicatiosn 
any(duplicated(DATASETS$meta_ts$mts_owner_id)) # should be FALSE

# For locations
DATASETS$location <- DATASETS$location %>%
  rowwise() %>%
  mutate(loc_alt = if_else(
    is.na(loc_alt),
    get_nearest_alt(loc_long, loc_lat, dem_data), # fill from DEM
    loc_alt                                      # keep existing
  )) %>%
  ungroup()

# # For sites
# DATASETS$sites <- DATASETS$sites %>%
#   rowwise() %>%
#   mutate(site_alt = if_else(
#     is.na(site_alt),
#     get_nearest_alt(site_long, site_lat, dem_data),
#     site_alt
#   )) %>%
#   ungroup()
## check if clm_ts cts_sensor_id are in meta_ts mts_owner_id
all(DATASETS$clim_ts$cts_sensor_id %in% DATASETS$meta_ts$mts_owner_id) # should be TRUE
all(DATASETS$meta_ts$mts_owner_id %in% DATASETS$clim_ts$cts_sensor_id) # should be TRUE
# If not TRUE, you need to check why and fix it before pushing the data
# 2. Check mapping: cts_sensor_id (clim_ts) must exist in mts_owner_id (meta_ts)
unmatched_sensors <- setdiff(unique(DATASETS$clim_ts$cts_sensor_id), unique(DATASETS$meta_ts$mts_owner_id))

if(length(unmatched_sensors) > 0) {
  cat("The following sensors in clim_ts do not exist in meta_ts:\n")
  print(unmatched_sensors)
  stop("Sensor mismatch detected. Please update meta_ts before pushing clim_ts.")
} else {
  cat("All sensors in clim_ts have a matching mts_owner_id in meta_ts.\n")
}
## check sensor height

unique(DATASETS$meta_ts$mts_sensor_height)

DATASETS$loggers <- DATASETS$loggers %>%
  mutate(log_brand = ifelse(is.na(log_brand), "NA", log_brand))
DATASETS$loggers <- DATASETS$loggers %>%
  mutate(log_type = ifelse(is.na(log_type), "NA", log_type))
DATASETS$loggers <- DATASETS$loggers %>%
  mutate(log_serial_number = ifelse(is.na(log_serial_number), "NA", log_serial_number))



people_added = push.people(people.df = DATASETS$people)

added.locations = push.locations(location.df = DATASETS$location)

experiments_added = push.experiments(experiment.df = DATASETS$experiments)

experiments_added  <- experiments_added  %>%
  dplyr::distinct(exp_name, .keep_all = TRUE)

DATASETS$sites$loc_long <- round(DATASETS$sites$loc_long, 6)
DATASETS$sites$loc_lat  <- round(DATASETS$sites$loc_lat, 6)

sites_added = push.sites(DATASETS$sites)

loggers_added <- push.loggers(DATASETS$loggers)

#DBI::dbExecute(connec, "DELETE FROM meta_ts WHERE mts_bexis_id = 77;")

meta_ts_added = push.meta.ts.s(DATASETS$meta_ts)

DATASETS$clim_ts$cts_timestamp <- format(
  DATASETS$clim_ts$cts_timestamp,
  format = "%Y-%m-%d %H:%M:%S",
  tz = "UTC"
)

#clim_ts_added = push.clim.ts.bulk(DATASETS$clim_ts,connec)

batch_size <- 500000
## start from Processing rows 6500001 to 7e+06 of 23629780
n <- nrow(DATASETS$clim_ts)

for (start in seq(13500001, n, by = batch_size)) {
  
  end <- min(start + batch_size - 1, n)
  
  message(
    "Processing rows ",
    start,
    " to ",
    end,
    " of ",
    n
  )
  
  batch <- DATASETS$clim_ts[start:end, ]
  
  push.clim.ts.bulk(
    batch,
    connec
  )
}






