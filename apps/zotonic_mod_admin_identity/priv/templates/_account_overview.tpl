{% if m.admin_identity.can_view_account[id] %}
    <div class="row" id="account-overview">
        <div class="col-md-8">
            <section class="widget">
                <h3 class="widget-header">{_ Sign-in methods _}</h3>
                <div class="widget-content">
                    {% include "_account_summary.tpl" id=id %}
                    <a class="btn btn-default btn-sm" href="{% if security_url %}{{ security_url|escape }}{% else %}{% url admin_user_account id=id tab="security" %}{% endif %}">{_ Manage sign-in and recovery _}</a>
                </div>
            </section>
            {% if id.is_editable %}
                {% include "_account_email_overview.tpl" id=id %}
            {% endif %}
        </div>
        <div class="col-md-4">
            {% if id.is_editable and not m.acl.is_read_only and (m.modules.active.mod_translation or m.modules.active.mod_l10n) %}
                <section class="widget">
                    <h3 class="widget-header">{_ Preferences _}</h3>
                    <form id="account-preferences" class="widget-content" method="post" action="postback">
                        {% include "_account_preference_fields.tpl" id=id %}
                        <button class="btn btn-primary btn-sm" type="submit">{_ Save preferences _}</button>
                    </form>
                    {% wire id="account-preferences" type="submit" postback={account_preferences id=id} delegate=`mod_admin_identity` %}
                </section>
            {% elseif id.pref_language or id.pref_tz %}
                <section class="widget">
                    <h3 class="widget-header">{_ Preferences _}</h3>
                    <div class="widget-content">
                        {% if id.pref_language %}<p>{_ Language _} {{ id.pref_language|escape }}</p>{% endif %}
                        {% if id.pref_tz %}<p>{_ Timezone _} {{ id.pref_tz|escape }}</p>{% endif %}
                    </div>
                </section>
            {% endif %}
            {% all include "_account_overview_extra.tpl" id=id %}
        </div>
    </div>
{% endif %}
