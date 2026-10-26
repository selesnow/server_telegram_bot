## start menu command
start <- function(bot, update) {

  # write userdata
  add_user(update)
  
  # log
  # вытягиваем сообщение
  msg <- update$effective_message()
  
  # логируем основную информацию
  lg$info(
    message_id   = msg$message_id,
    session_id   = get_session_id(),
    bot_function = 'start',
    chat_id      = update$from_chat_id(),
    chat_title   = update$effective_chat()$title,
    user_id      = update$from_user_id(),
    msg_text     = msg$text,
    entities     = FALSE
  )
  
  # логируем доп инфу по команде
  if ( length(msg$entities) > 0 ) {
    
    for ( ent in msg$entities ) {
      lg$info(
        session_id = get_session_id(),
        message_id = msg$message_id,
        offset     = ent$offset,
        length     = ent$length,
        type       = ent$type,
        url        = ent$url,
        entities = TRUE
      )
      
    }
    
  }
  
  # set state
  set_state(update$from_chat_id(),
            update$from_user_id(),
            'start')
  
  # Получаем актуальную ссылку на приложение
  # если ngrok недоступен, меню показывается без кнопки Server Manager
  ngrok_url <- tryCatch({
    ngrok_info <- request("http://127.0.0.1:4040/api/tunnels") %>%
      req_timeout(5) %>%
      req_perform() %>%
      resp_body_json()

    # Берём первый HTTPS туннель
    ngrok_info$tunnels[[1]]$public_url
  }, error = function(err) NULL)

  # основное меню
  keys <- list(
    list(KeyboardButton("Поставить задачу")),
    list(KeyboardButton("Помощь")),
    list(KeyboardButton("Список задач")),
    list(KeyboardButton("Меню запуска задач")),
    list(KeyboardButton("Тихие задачи")),
    list(KeyboardButton("Полный список задач")),
    list(KeyboardButton("Получить id чата"))
  )

  # Server Manager доступен только в приватных чатах
  if (update$message$chat$type == "private" && ! is.null(ngrok_url)) {
    keys <- c(list(list(KeyboardButton("Server Manager", web_app = ngrok_url))), keys)
  }

  RKM <- ReplyKeyboardMarkup(
    keyboard = keys,
    resize_keyboard = TRUE,
    one_time_keyboard = FALSE
  )

  # Send Custom Keyboard
  bot$sendMessage(update$from_chat_id(),
                  text = "Выберите команду",
                  reply_markup = RKM)
  
}
