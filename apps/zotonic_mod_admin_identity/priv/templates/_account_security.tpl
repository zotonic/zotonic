{% if m.admin_identity.can_view_account[id] %}
    <div id="account-security" class="row">
        <div class="col-md-6">
            <section id="account-credentials" class="widget">
                <h3 class="widget-header">{_ Sign-in methods _}</h3>
                <div class="widget-content">
                    {% include "_account_credentials.tpl" id=id %}
                </div>
            </section>
        </div>
        <div class="col-md-6">
            {% if id.is_editable and not m.acl.is_read_only %}
                <section id="account-email" class="widget">
                    <h3 class="widget-header">{_ Email addresses _}</h3>
                    <div class="widget-content">
                        <p>{_ Verify an address before selecting it as your primary address. _}</p>
                        {% include "_admin_edit_content_address_email.person.tpl" id=id %}
                    </div>
                </section>
            {% endif %}
            {% include "_account_services.tpl" id=id %}
            {% all include "_account_security_extra.tpl" id=id %}
        </div>
    </div>
{% endif %}
