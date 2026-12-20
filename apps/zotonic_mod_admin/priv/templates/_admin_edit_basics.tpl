{% extends "admin_edit_widget_i18n.tpl" %}

{% block widget_before %}
    {% if editorial %}{% include "_admin_edit_article_context.tpl" %}{% endif %}
{% endblock %}

{% block widget_title %}
{_ Basic _}
<div class="widget-header-tools"></div>
{% endblock %}

{% block widget_i18n_tab_class %}item{% endblock %}
{% block widget_show_minimized %}false{% endblock %}
{% block widget_id %}edit-basics{% endblock %}

{% block widget_content %}
    {% optional include "_translation_status.tpl" %}
    {% catinclude "_admin_edit_basics_form.tpl" id
                  r_language=r_language
                  is_i18n=is_i18n
                  lang=lang
                  lang_code=lang_code
                  lang_code_with_brackets=lang_code_with_brackets
                  lang_code_with_dollar=lang_code_with_dollar
                  lang_code_for_id=lang_code_for_id
    %}
{% endblock %}
