{% extends "admin_base.tpl" %}
{% block title %}{_ Privacy _}{% endblock %}
{% block content %}
<div class="admin-header"><h2>{_ Privacy _}</h2></div>
{% if m.acl.is_admin_editable %}
    {% all include "_admin_config_privacy_panel.tpl" %}
    <p class="help-block">{_ Privacy settings are managed by the modules that collect or publish information. _}</p>
{% else %}
    <p class="alert alert-info">{_ You do not have permission to change privacy settings. _}</p>
{% endif %}
{% endblock %}
