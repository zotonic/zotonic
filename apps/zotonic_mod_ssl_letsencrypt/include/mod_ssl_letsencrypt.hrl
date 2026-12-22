%% first: publish one TXT value or remove that exact value. Return ok,
%% {error, Reason}, or undefined for a provider handled by another observer.
-record(ssl_letsencrypt_dns, {
    action :: present | cleanup,
    provider :: binary(),
    zone :: binary(),
    name :: binary(),  % Absolute DNS owner, without a trailing dot
    value :: binary()
}).
