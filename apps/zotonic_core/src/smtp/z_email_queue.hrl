%% Shared Mnesia schema. Both insertion paths set retry_on explicitly.
-record(email_queue, {id, retry_on, retry=0,
                      recipient, email, created=os:timestamp(), sent,
                      pickled_context, last_error}).
