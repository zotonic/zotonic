{% if m.modules.active.mod_translation %}
    <div class="form-group">
        <label class="control-label" for="pref_language">{_ Language _}</label>
        <div>
            <select class="form-control" id="pref_language" name="pref_language">
                <option></option>
                {% for code,lang in m.translation.language_list_enabled %}
                    <option {% if id.pref_language == code %}selected{% endif %} value="{{ code }}">{{ lang.name }}</option>
                {% endfor %}
            </select>
        </div>
    </div>
{% endif %}

{% if m.modules.active.mod_l10n %}
    <div class="form-group">
        <label class="control-label" for="pref_tz">{_ Timezone _}</label>
        <div>
            <select class="form-control" id="pref_tz" name="pref_tz">
                <option></option>
                {% include "_l10n_timezone_options.tpl" timezone=id.pref_tz %}
            </select>
        </div>
    </div>
{% endif %}
