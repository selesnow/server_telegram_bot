opencode <- function(bot, update, args) {
  add_user(update)

  msg <- update$effective_message()

  lg$info(
    message_id   = msg$message_id,
    session_id   = get_session_id(),
    bot_function = 'opencode',
    chat_id      = update$from_chat_id(),
    chat_title   = update$effective_chat()$title,
    user_id      = update$from_user_id(),
    msg_text     = msg$text,
    entities     = FALSE
  )

  if (length(msg$entities) > 0) {
    for (ent in msg$entities) {
      lg$info(
        session_id = get_session_id(),
        message_id = msg$message_id,
        offset     = ent$offset,
        length     = ent$length,
        type       = ent$type,
        url        = ent$url,
        entities   = TRUE
      )
    }
  }

  if (!check_previlegies(update$from_user_id(), 'ai')) {
    bot$sendMessage(
      chat_id    = update$from_chat_id(),
      parse_mode = "html",
      text       = paste0("\U00026D4 У вас не достаточно прав для использования OpenCode!")
    )

    lg$warn(
      message_id   = msg$message_id,
      session_id   = get_session_id(),
      bot_function = 'opencode',
      chat_id      = update$from_chat_id(),
      chat_title   = update$effective_chat()$title,
      user_id      = update$from_user_id(),
      msg_text     = 'нет прав',
      entities     = FALSE
    )

    return()
  }

  user_query <- sub("^/opencode(@\\w+)?\\s*", "", msg$text)
  if (is.null(user_query) || is.na(user_query) || nchar(trimws(user_query)) == 0) {
    user_query <- paste(args, collapse = " ")
  }

  if (length(args) == 0 && nchar(trimws(user_query)) == 0) {
    bot$sendMessage(
      chat_id    = update$from_chat_id(),
      parse_mode = "html",
      text       = "\U00002139 Укажите запрос после команды <code>/opencode</code>.\nПример: <code>/opencode Проверь статус задач на сервере</code>"
    )
    return()
  }

  msg_wait <- bot$sendMessage(
    chat_id             = update$from_chat_id(),
    text                = "\U000023F3 Запрос передан в OpenCode, ожидайте ответ...",
    reply_to_message_id = msg$message_id
  )

  target_chat_id <- update$from_chat_id()
  token          <- bot_api_token
  reply_msg_id   <- msg$message_id
  wait_msg_id    <- msg_wait$message_id

  promises::future_promise({

    library(stringr)
    library(telegram.bot)

    tryCatch({
      current_user <- Sys.getenv("USERNAME", "Alsey")
      user_email   <- paste0("opencode_", tolower(current_user), "@netpeak.group")
      token_env    <- paste0("OPENCODE_TG_TOKEN_", paste(sample(c(0:9, letters), 8, replace = TRUE), collapse = ""))

      Sys.setenv(
        GIT_AUTHOR_NAME     = paste0("OpenCode (", current_user, ")"),
        GIT_AUTHOR_EMAIL    = user_email,
        GIT_COMMITTER_NAME  = paste0("OpenCode (", current_user, ")"),
        GIT_COMMITTER_EMAIL = user_email
      )
      do.call(Sys.setenv, setNames(list(token), token_env))
      on.exit(do.call(Sys.unsetenv, list(token_env)), add = TRUE)

      work_dir <- "C:\\scripts"
      old_wd   <- setwd(work_dir)
      on.exit(setwd(old_wd), add = TRUE)

      clean_query <- str_replace_all(user_query, '"', "'")

      cmd_prompt <- paste0(
        "Ты запущен автономно в неинтерактивном режиме по запросу пользователя из Telegram-бота. ",
        "Отвечай на русском языке, если пользователь не попросил иначе. ",
        "Запрос пользователя: ",
        "--- ",
        clean_query,
        " --- ",
        "КРИТИЧЕСКИ ВАЖНО: Для отправки итогового ответа ты ОБЯЗАН использовать навык 'telegram-sender'. ",
        "Токен бота доступен в переменной среды ", token_env, ". ",
        "Вызови скрипт навыка в PowerShell и отправь ответ в тот же чат с параметрами: ",
        "--token \"$env:", token_env, "\" --chat-id \"", target_chat_id,
        "\" --delete-message-id \"", wait_msg_id, "\". ",
        "Если ответ объемный, содержит код или таблицы, сохрани его во временный markdown-файл и передай флаг --file. ",
        "Ты обязан завершить выполнение отправкой сообщения через этот навык."
      )

      model <- "opencode/big-pickle"

      cli_args <- c(
        "run",
        "--model", model,
        "--dir", work_dir,
        "--auto",
        "--title", paste0("tg-opencode-", wait_msg_id),
        shQuote(cmd_prompt, type = "cmd")
      )

      cat("\n[OPENCODE] Запуск команды для чата", target_chat_id, "\n")
      res_code <- system2(
        command = "opencode.cmd",
        args    = cli_args,
        stdout  = "",
        stderr  = ""
      )
      cat("[OPENCODE] Завершено с кодом:", res_code, "\n")

      if (res_code != 0) {
        stop(paste0("Процесс OpenCode завершился с кодом ошибки ", res_code))
      }

      try({
        bot_client <- Bot(token = token)
        bot_client$deleteMessage(chat_id = target_chat_id, message_id = wait_msg_id)
      }, silent = TRUE)

    }, error = function(e) {

      cat("[OPENCODE ERROR]:", e$message, "\n")

      try({
        bot_err <- Bot(token = token)
        bot_err$deleteMessage(chat_id = target_chat_id, message_id = wait_msg_id)
      }, silent = TRUE)

      try({
        bot_err <- Bot(token = token)
        bot_err$sendMessage(
          chat_id             = target_chat_id,
          parse_mode          = "html",
          reply_to_message_id = reply_msg_id,
          text                = paste0("\U000274C Ошибка при выполнении запроса OpenCode: ", e$message)
        )
      })

    })

  })

}
