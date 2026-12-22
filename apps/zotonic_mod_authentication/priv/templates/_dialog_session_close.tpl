<p>
    {_ You’ll need to log in again on this device and on every other device, even if you chose “Keep me logged in”. _}
</p>

<p>
    {_ Any password reset links you’ve already requested will stop working. Your password and passkeys won’t change. _}
</p>

<div class="modal-footer">
    {% button class="btn btn-danger" text=_"Log out on all devices"
        postback={close_all_sessions}
        delegate=`mod_authentication`
    %}
    {% button class="btn btn-default" text=_"Cancel"
        action={dialog_close}
    %}
</div>
