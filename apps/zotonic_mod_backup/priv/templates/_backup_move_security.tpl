<div class="checkbox"><label><input type="checkbox" name="tls" value="1" checked> {_ TLS certificates and private keys for matching hostnames and aliases _}</label></div>
<div class="checkbox"><label><input type="checkbox" name="dkim" value="1" checked> {_ DKIM keys for a matching email domain _}</label></div>
<div class="checkbox"><label><input type="checkbox" name="dns" value="1"> {_ Let’s Encrypt DNS credentials for matching hostnames. These may grant access to other domains. _}</label></div>
<div class="checkbox"><label><input type="checkbox" name="extra" value="1"> {_ Additional files listed in backup_transfer_security_files on both servers for matching hostnames _}</label></div>
<p class="help-block">{_ For the same public hostname, keep DNS pointing to the old server until handover. Verify the certificate, renewal settings and DKIM before completing the move. _}</p>
