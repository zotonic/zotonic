{% button class="btn btn-danger btn-xs account-disconnect" text=_"Disconnect…"
    action={confirm is_danger text=_"Disconnect this identity and sign the user out?" ok=_"Disconnect"
        postback={account_disconnect id=id idn_id=identity_id} delegate=`mod_admin_identity`}
%}
