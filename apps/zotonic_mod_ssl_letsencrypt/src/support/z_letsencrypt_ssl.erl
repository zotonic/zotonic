%% @author Guillaume Bour <guillaume@bour.cc>
%% @copyright 2015-2020 Guillaume Bour
%% @doc Manage RSA keys, sign ACME requests and generate certificate signing requests.
%% @end

%% Copyright 2015-2020 Guillaume Bour
%% 
%% Licensed under the Apache License, Version 2.0 (the "License");
%% you may not use this file except in compliance with the License.
%% You may obtain a copy of the License at
%% 
%% http://www.apache.org/licenses/LICENSE-2.0
%% 
%% Unless required by applicable law or agreed to in writing, software
%% distributed under the License is distributed on an "AS IS" BASIS,
%% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
%% See the License for the specific language governing permissions and
%% limitations under the License.

-module(z_letsencrypt_ssl).
-author("Guillaume Bour <guillaume@bour.cc>").

-export([rsa_key_bits/0, private_key/2, sign/2, cert_request/3, cert_autosigned/3, certificate/3]).

-include_lib("public_key/include/public_key.hrl").
-include_lib("kernel/include/logger.hrl").

%% @doc Default size for new account and certificate RSA keys, following
%% Let's Encrypt's RSA certificate recommendation of December 2026.
-spec rsa_key_bits() -> pos_integer().
rsa_key_bits() ->
    3072.

% create key
-spec private_key(undefined|{new, file:filename_all()}|file:filename_all(), file:filename_all()) -> z_letsencrypt:ssl_privatekey().
private_key(undefined, CertsPath) ->
    private_key({new, "letsencrypt.key"}, CertsPath);

private_key({new, KeyFile}, CertsPath) ->
    FileName = filename:join(CertsPath, KeyFile),
    Cmd = "openssl genrsa -out '" ++ z_letsencrypt_utils:str(FileName)
        ++ "' " ++ integer_to_list(rsa_key_bits()),
    _R = os:cmd(Cmd),
    private_key(FileName, CertsPath);

private_key(KeyFile, _) ->
    % Only public metadata and the path may enter gen_statem callback
    % arguments. OTP can print those arguments even with format_status/1.
    #{b64 => public_components(read_key(KeyFile)), file => KeyFile}.

public_components(#'RSAPrivateKey'{modulus = N, publicExponent = E}) ->
    {z_letsencrypt_utils:b64encode(binary:encode_unsigned(N)),
     z_letsencrypt_utils:b64encode(binary:encode_unsigned(E))}.

read_key(KeyFile) ->
    try
        {ok, Pem} = file:read_file(KeyFile),
        [Entry] = public_key:pem_decode(Pem),
        #'RSAPrivateKey'{} = public_key:pem_entry_decode(Entry)
    catch
        _:_ -> error(invalid_private_key)
    end.

%% Fail closed if the account key was replaced during an order.
-spec sign(z_letsencrypt:ssl_privatekey(), binary()) -> binary().
sign(#{file := KeyFile, b64 := Expected}, Data) ->
    Key = read_key(KeyFile),
    Expected = public_components(Key),
    try public_key:sign(Data, sha256, Key)
    catch
        _:_ -> error(signing_failed)
    end.

-spec cert_request(z_letsencrypt:domain(), file:filename_all(), list(z_letsencrypt:domain())) -> z_letsencrypt:ssl_csr().
cert_request(Domain, CertsPath, SANs) ->
    true = z_letsencrypt_utils:check_host(Domain),
    true = lists:all(fun z_letsencrypt_utils:check_san/1, SANs),
    DomainStr = z_letsencrypt_utils:str(Domain),
    KeyFile  = filename:join(CertsPath, DomainStr ++ ".key"),
    CertFile = filename:join(CertsPath, DomainStr ++ ".csr"),
    {ok, CertFile} = mkcert(request, DomainStr, CertFile, KeyFile, SANs),
    case file:read_file(CertFile) of
        {ok, RawCsr} ->
            [{'CertificationRequest', Csr, not_encrypted}] = public_key:pem_decode(RawCsr),
            z_letsencrypt_utils:b64encode(Csr);
        {error, enoent} ->
            ?LOG_ERROR(#{
                in => zotonic_mod_ssl_letsencrypt,
                message => <<"cert_request: cert file not found">>,
                result => error,
                reason => enoent,
                file => CertFile
            }),
            throw(file_not_found);
        {error, Err} ->
            ?LOG_ERROR(#{
                in => zotonic_mod_ssl_letsencrypt,
                message => <<"cert_request: unknown error reading cert file">>,
                result => error,
                reason => Err,
                file => CertFile
            }),
            throw(unknown_error)
    end.

% domain certificate only
certificate(Domain, DomainCert, CertsPath) ->
    true = z_letsencrypt_utils:check_host(Domain),
    DomainStr = z_letsencrypt_utils:str(Domain),
    FileName = filename:join(CertsPath, DomainStr ++ ".crt"),
    file:write_file(FileName, DomainCert),
    FileName.

% create temporary (1 day) certificate with subjectAlternativeName
% used for tls-sni-01 challenge
-spec cert_autosigned(z_letsencrypt:domain(), file:filename_all(), list(z_letsencrypt:domain())) -> {ok, file:filename_all()}.
cert_autosigned(Domain, KeyFile, SANs) ->
    true = z_letsencrypt_utils:check_host(Domain),
    true = lists:all(fun z_letsencrypt_utils:check_san/1, SANs),
    DomainStr = z_letsencrypt_utils:str(Domain),
    KeyDir = filename:dirname(KeyFile),
    CertFile = filename:join(KeyDir, DomainStr ++ "-tlssni-autosigned.pem"),
    mkcert(autosigned, Domain, CertFile, KeyFile, SANs).


-spec mkcert(request|autosigned, z_letsencrypt:domain(), file:filename_all(), file:filename_all(), list(z_letsencrypt:domain())) -> {ok, file:filename_all()}.
mkcert(Type, Domain, OutName, Keyfile, SANs) ->
    [CommonName | _] = Names = z_letsencrypt_utils:identifiers(Domain, SANs),
    NamesNr = lists:zip(Names, lists:seq(1,length(Names))),
    Cnf = [
        "[req]\n",
        "distinguished_name = req_distinguished_name\n",
        "x509_extensions = v3_req\n",
        "prompt = no\n",
        "[req_distinguished_name]\n",
        "CN = ", CommonName, "\n",
        "[v3_req]\n",
        "subjectAltName = @alt_names\n",
        "[alt_names]\n"
    ] ++ [
        [ "DNS.", integer_to_list(Nr), " = ", Name, "\n" ] || {Name, Nr} <- NamesNr
    ],
    ConfDir = filename:dirname(OutName),
    ConfFile = filename:join(ConfDir, "letsencrypt_san_openssl." ++ z_letsencrypt_utils:str(Domain) ++ ".cnf"),
    ok = file:write_file(ConfFile, Cnf),
    Cmd = io_lib:format("openssl req -new -key '~s' -sha256 -out '~s' -config '~s'",
                        [Keyfile, OutName, ConfFile]),
    Cmd1 = case Type of
        request    -> [Cmd | " -reqexts v3_req" ];
        autosigned -> [Cmd | " -extensions v3_req -x509 -days 1" ]
    end,
    _Status = os:cmd(Cmd1),
    file:delete(ConfFile),
    {ok, OutName}.

