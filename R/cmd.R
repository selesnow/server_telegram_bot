# запустить команду на сервере --------------------------------------------
cmd <- function(bot, update, args) {

  promises::future_promise(
    {
      chat_id <- update$from_chat_id()
      msg_id  <- update$effective_message()$message_id

      tryCatch(
        {
          # write userdata
          add_user(update)

          # log
          # вытягиваем сообщение
          msg <- update$effective_message()

          # логируем основную информацию
          lg$info(
            message_id   = msg$message_id,
            session_id   = get_session_id(),
            bot_function = 'cmd',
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

          if ( ! check_previlegies(update$from_user_id(), 'cmd') ) {

            # отправляем сообщение в телеграм
            bot$sendMessage(chat_id = chat_id,
                            parse_mode = "html",
                            text = paste0("\U00026D4 У вас не достаточно прав для запуска команд на сервере!"))

            # log
            lg$warn(
              message_id   = msg$message_id,
              session_id   = get_session_id(),
              bot_function = 'cmd',
              chat_id      = update$from_chat_id(),
              chat_title   = update$effective_chat()$title,
              user_id      = update$from_user_id(),
              msg_text     = 'нет прав',
              entities     = FALSE
            )

          } else {

            cmd_line <- paste(args, collapse = " ")

            if ( !nzchar(trimws(cmd_line)) ) {

              bot$sendMessage(chat_id = chat_id,
                              text = "Укажите команду после /cmd, например: /cmd echo привет",
                              reply_to_message_id = msg_id)

            } else {

              # запускаем через cmd.exe (system() на сервере ищет exe напрямую, без оболочки),
              # перед командой переключаем консоль на UTF-8 (chcp 65001), иначе утилиты отдают cp866,
              # stderr добавляется к stdout, ограничение по времени 60 секунд
              cmd_out <- suppressWarnings(
                system2('cmd.exe',
                        args    = c('/s', '/c', paste0('"chcp 65001 >nul & ', cmd_line, '"')),
                        stdout  = TRUE,
                        stderr  = TRUE,
                        timeout = 60)
              )

              cmd_status <- attr(cmd_out, 'status')
              if ( is.null(cmd_status) ) cmd_status <- 0L

              # вывод в UTF-8, если это не так (программа не уважает chcp), пробуем cp866
              Encoding(cmd_out) <- 'UTF-8'
              if ( !all(validUTF8(cmd_out)) ) {
                cmd_out <- iconv(cmd_out, from = 'CP866', to = 'UTF-8')
              }
              cmd_text <- paste(cmd_out, collapse = "\n")
              if ( is.na(cmd_text) || !nzchar(trimws(cmd_text)) ) cmd_text <- '(пустой вывод)'

              # экранируем html и обрезаем под лимит Telegram (4096 символов)
              escape_html <- function(x) {
                x %>% gsub('&', '&amp;', ., fixed = TRUE) %>% gsub('<', '&lt;', ., fixed = TRUE) %>% gsub('>', '&gt;', ., fixed = TRUE)
              }

              truncated <- FALSE
              keep      <- nchar(cmd_text)

              while ( nchar(escape_html(substr(cmd_text, 1, keep))) > 3500 ) {
                keep      <- floor(keep * 0.8)
                truncated <- TRUE
              }

              cmd_text <- escape_html(substr(cmd_text, 1, keep))

              if ( cmd_status == 124 ) {
                header <- "<b>Команда прервана по таймауту (60 сек.)</b>"
              } else {
                header <- paste0("<b>Результат</b> (код возврата: ", cmd_status, ")")
              }

              if ( truncated ) header <- paste0(header, "\n<i>вывод обрезан</i>")

              bot$sendMessage(chat_id = chat_id,
                              text = paste0(header, "\n\n<pre>", cmd_text, "</pre>"),
                              reply_to_message_id = msg_id,
                              parse_mode = 'HTML')

            }

          }
        },
        error = function(err) {

          # log
          try(lg$error(
            session_id   = get_session_id(),
            bot_function = 'cmd',
            msg_text     = paste('ошибка:', conditionMessage(err))
          ), silent = TRUE)

          # сообщаем пользователю без разметки, чтобы текст ошибки не ломал отправку
          try(bot$sendMessage(chat_id = chat_id,
                              text = paste0("Ошибка выполнения команды: ", conditionMessage(err)),
                              reply_to_message_id = msg_id),
              silent = TRUE)
        }
      )
    }
  )
}