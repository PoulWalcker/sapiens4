# Voice messages

Audio arrives in pieces of up to 5 s and is cut into voice messages of up to one
minute; a recording stops at 60 minutes. Transcription runs only on this computer
through whisper-server (`SAPIENS_WHISPER_URL`, default `http://127.0.0.1:8178`);
audio never leaves it.

Rules the code relies on:

- A resent piece is answered with the voice messages it created the first time,
  so a phone that lost the reply still learns their ids.
- Sent or cancelled voice messages never return to a composer, a phone or the
  transcriber. Cancelling a recording is safe to repeat.
- Saved progress is read strictly: damaged state is an error, never zeros, because
  it decides piece order and message numbers.
- A transcript is written onto the attachment as it is when Whisper answers, not
  as it was read: the message may have been sent in the meantime.
- Shutdown closes the transcriber's sockets before waiting for it to cancel; on
  Windows a blocked socket read does not stop otherwise. Idle HTTP pooling is off
  so no finished request leaves a socket open that shutdown cannot see.
