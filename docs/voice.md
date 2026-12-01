# Voice messages

Pieces up to 5 s, messages up to 1 min, recordings up to 60 min. Transcription stays
on this computer (whisper-server, `SAPIENS_WHISPER_URL`).

- A resent piece returns the ids it created the first time.
- Sent or cancelled messages never come back; cancelling is repeatable.
- Damaged progress is an error, never zeros.
- A transcript is saved onto the attachment as it is now, not as it was read.
- A Sapi gets the transcript only; each voice message goes in its own chat message.
- The app uploads to the chat where recording started and sends per chat, in order.
