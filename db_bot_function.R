# ###########################################################
# Function for work bot with database
#
# Все запросы к БД выполняются с параметрами (?), значения в SQL строку не подставляются

# допустимые привилегии
valid_privileges <- c('run', 'run_menu', 'quite_tasks', 'task', 'autofix_disable', 'data_reload',
                      'ya_auth', 'stop', 'update_db', 'priv', 'users', 'files', 'cmd', 'ai')

# id (user_id, chat_id) в текст без экспоненты, SQLite сам приведёт его к числу
.id_chr <- function(x) format(x, scientific = FALSE, trim = TRUE)

# get current chat state
get_state <- function(chat_id, username) {

  con <- dbConnect(SQLite(), cfg$db_settings$db_path)
  on.exit(dbDisconnect(con), add = TRUE)

  chat_state <- dbGetQuery(con,
                           "SELECT state FROM chat_state WHERE chat_id = ? AND username = ?",
                           params = list(.id_chr(chat_id), as.character(username)))$state

  if ( length(chat_state) == 0 ) return(FALSE)

  return(unlist(chat_state))

}

# set current chat state
set_state <- function(chat_id, username, state) {

  con <- dbConnect(SQLite(), cfg$db_settings$db_path)
  on.exit(dbDisconnect(con), add = TRUE)

  # upsert состояние чата
  dbExecute(con,
            "INSERT INTO chat_state (chat_id, username, state)
                VALUES(?, ?, ?)
                ON CONFLICT(chat_id, username)
                DO UPDATE SET state = excluded.state;",
            params = list(.id_chr(chat_id), as.character(username), as.character(state))
  )

}

# write chat data
set_chat_data <- function(chat_id, username, field, value) {

  if ( ! field %in% c('login') ) stop('Недопустимое поле chat_data: ', field)

  con <- dbConnect(SQLite(), cfg$db_settings$db_path)
  on.exit(dbDisconnect(con), add = TRUE)

  # upsert данных чата
  dbExecute(con,
            sprintf("INSERT INTO chat_data (chat_id, username, %s)
                VALUES(?, ?, ?)
                ON CONFLICT(chat_id, username)
                DO UPDATE SET %s = excluded.%s;", field, field, field),
            params = list(.id_chr(chat_id), as.character(username), as.character(value))
  )

}

# read chat data
get_chat_data <- function(chat_id, username, field) {

  if ( ! field %in% c('login') ) stop('Недопустимое поле chat_data: ', field)

  con <- dbConnect(SQLite(), cfg$db_settings$db_path)
  on.exit(dbDisconnect(con), add = TRUE)

  data <- dbGetQuery(con,
                     sprintf("SELECT %s FROM chat_data WHERE chat_id = ? AND username = ?;", field),
                     params = list(.id_chr(chat_id), as.character(username))
  )

  return(data[[field]])

}

# add user
add_user <- function(update = update) {

  # get variables
  msg        <- update$effective_message()
  user_id    <- msg$from$id
  is_bot     <- msg$from$is_bot
  first_name <- msg$from$first_name
  last_name  <- msg$from$last_name
  username   <- msg$from$username

  # нет имени или фамилии - пустая строка, нет username - NULL
  txt <- function(x) if ( is.null(x) || length(x) == 0 ) '' else as.character(x)

  con <- dbConnect(SQLite(), cfg$db_settings$db_path)
  on.exit(dbDisconnect(con), add = TRUE)

  # upsert пользователя
  dbExecute(con,
            "INSERT INTO bot_users (user_id, is_bot, first_name, last_name, last_activity, username)
                VALUES(?, ?, ?, ?, ?, ?)
                ON CONFLICT(user_id)
                DO UPDATE SET
                is_bot        = excluded.is_bot,
                first_name    = excluded.first_name,
                last_name     = excluded.last_name,
                last_activity = excluded.last_activity,
                username      = excluded.username;",
            params = list(.id_chr(user_id),
                          as.integer(isTRUE(is_bot)),
                          txt(first_name),
                          txt(last_name),
                          as.character(Sys.time()),
                          if ( is.null(username) ) NA_character_ else as.character(username))
  )

}

# get_user_info
db_get_user_info <- function(username) {

  con <- dbConnect(SQLite(), cfg$db_settings$db_path)

  user_info <-
    dbGetQuery(con,
               "SELECT *
            FROM bot_users bu
            LEFT JOIN users_previlegies up
            ON bu.user_id = up.user_id
            WHERE LOWER(bu.username) = ?",
               params = list(tolower(as.character(username)))
    )

  dbDisconnect(con)
  
  if ( length(user_info$user_id) < 1 ) {
    
    return(NULL)
    
  } else {
    
    user_info <- list(
      username = unique(user_info$username),
      user_id = unique(user_info$user_id),
      first_name = unique(user_info$first_name),
      last_name = unique(user_info$last_name),
      last_activity = unique(user_info$last_activity),
      previlegies = list(
        priv = user_info$command,
        priv_add_datetime = user_info$add_datetime
      )
    )
    
    return(user_info)
    
  }
  
}

# get_user_id
get_user_id <- function(first_name, last_name) {

  con <- dbConnect(SQLite(), cfg$db_settings$db_path)
  on.exit(dbDisconnect(con), add = TRUE)

  all_ids <-
    dbGetQuery(con,
               "SELECT user_id
            FROM bot_users
            WHERE
            first_name = ?
            AND last_name = ?;",
               params = list(as.character(first_name), as.character(last_name))
    )

  if ( length(all_ids$user_id) < 1 ) {

    return(NULL)

  } else {

    ids <- str_c(all_ids$user_id, collapse = ', ')

    return(ids)

  }

}

# add privilegies
add_privilege <- function(user_id, command) {

  # возвращает TRUE или текст ошибки, исключения не бросает что бы не падал бот
  if ( is.null(user_id) || length(user_id) == 0 ) return('Пользователь не найден!')

  # get_user_id может вернуть строку вида 'id1, id2'
  user_id <- trimws(strsplit(as.character(user_id), ',')[[1]])

  if ( length(user_id) != 1 ) return('Найдено несколько пользователей с таким именем, используйте команду add_priv_by_id!')
  if ( is.na(suppressWarnings(as.numeric(user_id))) ) return('Некорректный user_id!')

  if ( length(command) != 1 || is.na(command) || ! command %in% valid_privileges ) {
    return(paste0('Неизвестная привилегия, доступные значения: ', paste(valid_privileges, collapse = ', ')))
  }

  con <- dbConnect(SQLite(), cfg$db_settings$db_path)
  on.exit(dbDisconnect(con), add = TRUE)

  # upsert привилегии
  dbExecute(con,
            "INSERT INTO users_previlegies (user_id, command, add_datetime)
                VALUES(?, ?, ?)
                ON CONFLICT(user_id, command)
                DO UPDATE SET add_datetime = excluded.add_datetime;",
            params = list(user_id, command, as.character(Sys.time()))
  )

  return(TRUE)

}

# remove privilegies
remove_privilege <- function(user_id, command) {

  # возвращает TRUE или текст ошибки, исключения не бросает что бы не падал бот
  # (имя привилегии не проверяем, что бы можно было удалить устаревшие)
  if ( is.null(user_id) || length(user_id) == 0 ) return('Пользователь не найден!')

  user_id <- trimws(strsplit(as.character(user_id), ',')[[1]])

  if ( length(user_id) != 1 ) return('Найдено несколько пользователей с таким именем, используйте команду remove_priv_by_id!')
  if ( is.na(suppressWarnings(as.numeric(user_id))) ) return('Некорректный user_id!')
  if ( length(command) != 1 || is.na(command) ) return('Не указана привилегия!')

  con <- dbConnect(SQLite(), cfg$db_settings$db_path)
  on.exit(dbDisconnect(con), add = TRUE)

  dbExecute(con,
            "DELETE FROM users_previlegies
            WHERE
            user_id = ?
            AND command = ?;",
            params = list(user_id, command)
  )

  return(TRUE)

}

# check user previlegies
check_previlegies <- function(user_id, command) {

  con <- dbConnect(SQLite(), cfg$db_settings$db_path)
  on.exit(dbDisconnect(con), add = TRUE)

  previlegies <- dbGetQuery(con,
          "SELECT command
            FROM users_previlegies
            WHERE
            user_id = ?
            AND command = ?;",
          params = list(.id_chr(user_id), as.character(command)))

  if ( nrow(previlegies) > 0 ) {
    return(TRUE)
  } else {
    return(FALSE)
  }

}

# get session id
get_session_id <- function() {
  
  con <- dbConnect(SQLite(), cfg$db_settings$db_path)
  
  id <- 
    dbGetQuery(con, 
               "select max(session_id) as session_id from log_session_start")
  
  dbDisconnect(con)
  return(id$session_id)
  
}

# create table
df_to_tg <- function( table, align = NULL, indents = 3, parse_mode = 'Markdown' ) {
  
  # если выравнивание не задано то выравниваем по левому краю
  if ( is.null(align) ) {
    
    col_num <- length(table)
    align   <- str_c( rep('l', col_num), collapse = '' )
    
  }
  
  # проверяем правильно ли заданно выравнивание
  if ( length(table) != nchar(align) ) {
    
    align <- NULL
    
  }
  
  # новое выравнивание столбцов
  side <- sapply(1:nchar(align),
                 function(x) {
                   letter <- substr(align, x, x)
                   switch (letter,
                           'l' = 'right',
                           'r' = 'left',
                           'c' = 'both',
                           'left'
                   )
                 })
  
  # сохраняем имена
  t_names      <- names(table)
  
  # вычисляем ширину столбцов
  names_length <- sapply(t_names, nchar)
  value_length <- sapply(table, function(x) max(nchar(as.character(x))))
  max_length   <- ifelse(value_length > names_length, value_length, names_length)
  
  # подгоняем размер имён столбцов под их ширину + указанное в indents к-во пробелов
  t_names <- mapply(str_pad,
                    string = t_names,
                    width  = max_length + indents,
                    side   = side)
  
  # объединяем названия столбцов
  str_names <- str_c(t_names, collapse = '')
  
  # аргументы для фукнции str_pad
  rules <- list(string = table, width = max_length + indents, side = side)
  
  # поочереди переводим каждый столбец к нужному виду
  t_str <-   pmap_df( rules, str_pad )%>%
    unite("data", everything(), remove = TRUE, sep = '') %>%
    unlist(data) %>%
    str_c(collapse = '\n')
  
  # если таблица занимает более 4096 символов обрезаем её
  if ( nchar(t_str) >= 4021 ) {
    
    warning('Таблица составляет более 4096 символов!')
    t_str <- substr(t_str, 1, 4021)
    
  }
  
  # символы выделения блока кода согласно выбранной разметке
  code_block <- switch(parse_mode,
                       'Markdown' = c('```', '```'),
                       'HTML' = c('`', '`'))
  
  # переводим в code
  res <- str_c(code_block[1], str_names, t_str, code_block[2], sep = '\n')
  
  return(res)
}
