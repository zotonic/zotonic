{% extends "base_simple.tpl" %}

{% block title %}{_ Sessions overview _}{% endblock %}

{% block content %}
<div class="container">

<nav class="navbar navbar-default">
    <div class="container">
        <div class="navbar-header">
            <button type="button" class="navbar-toggle collapsed" data-toggle="collapse" data-target="#navbar" aria-expanded="false" aria-controls="navbar">
                <span class="sr-only">{_ Toggle navigation _}</span>
                <span class="icon-bar"></span>
                <span class="icon-bar"></span>
                <span class="icon-bar"></span>
            </button>
            <a class="navbar-brand" href="/">
                {{ m.site.title }} &mdash; <small>{{ m.req.host|escape }}</small>
            </a>
        </div>
    </div>
</nav>

<h1>{_ Sessions overview _}</h1>
{% all include "_sessions_user_actions.tpl" %}

<p>
    {_ On this page you can see the recent logins and the active sessions for your account: _}
    <a href="{{ m.acl.user.page_url }}"><strong>{{ m.acl.user.id.title }}</strong> (#{{ m.acl.user }})</a>
</p>

{% include "_sessions_overview.tpl" session_user_id=m.acl.user.id is_self_service %}
</div>
{% endblock %}
