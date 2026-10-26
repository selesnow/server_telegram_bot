server_manager <- function(bot, update) {
  
  # Получаем сактуальную ссылку на приложение
  # актуальная ссылка на приложение, если ngrok недоступен возвращается NULL
  ngrok_url <- tryCatch({
    ngrok_info <- request("http://127.0.0.1:4040/api/tunnels") %>%
      req_timeout(5) %>%
      req_perform() %>%
      resp_body_json()

    ngrok_info$tunnels[[1]]$public_url
  }, error = function(err) NULL)

  if ( is.null(ngrok_url) ) {
    bot$sendMessage(
      chat_id = update$from_chat_id(),
      text = "Server Manager сейчас недоступен (не запущен ngrok), попробуйте позже."
    )
    return()
  }
  
  # Создаём inline кнопку для запуска
  if (update$message$chat$type == "private") {
    appIKM <- InlineKeyboardMarkup(
      inline_keyboard = list(
        list(
          InlineKeyboardButton(text = 'Server Manager', web_app = ngrok_url)
        )
      )
    )
    
    # Send Inline Keyboard
    bot$sendMessage(
      chat_id = update$from_chat_id(), 
      text = "Запуск Server Manager", 
      reply_markup = appIKM
    )
  } else {
    # Send Inline Keyboard
    bot$sendMessage(
      chat_id = update$from_chat_id(), 
      text = "Web App можно запускать только в приватных чатах."
    )
  }
  
}