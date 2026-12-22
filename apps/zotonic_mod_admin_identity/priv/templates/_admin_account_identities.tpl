{% if m.acl.is_admin %}
    <section class="widget" id="account-identities">
        <h3 class="widget-header">{_ Identities _}</h3>
        <div class="widget-content">
            {% live template="_admin_account_identity_list.tpl" id=id topic=["bridge", "origin", "model", "identity", "event", id, "#"] %}
        </div>
    </section>
{% endif %}
