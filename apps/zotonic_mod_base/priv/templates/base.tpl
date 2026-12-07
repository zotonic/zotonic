{% extends "base_noscript.tpl" %}

{% block _html_head %}
  {% all include "_html_head.tpl" %}
  {% lib
      "bootstrap/css/bootstrap.css"
      "css/jquery.loadmask.css"
      "css/z.growl.css"
      "css/z.modal.css"
      "css/z.image-placeholder.css"
  %}
  {% block html_head_extra %}
  {% endblock %}
{% endblock %}

{% block _js_include %}
  {% include "_js_include.tpl" %}
  {% script %}
{% endblock%}
