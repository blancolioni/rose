procedure Schedule_Tests (Path : String);
--  Check Rose.TLS.Key_Schedule and Rose.TLS.Transcripts against the file
--  that schedule.py writes (#1863): every suite, KeyUpdate, and the
--  transcript after a HelloRetryRequest.
