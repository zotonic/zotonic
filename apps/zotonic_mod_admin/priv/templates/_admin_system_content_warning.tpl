<div class="system-content-warning" role="note">
    <i class="fa fa-exclamation-triangle" aria-hidden="true"></i>
    <div>
        <strong>{_ Proceed with care _}</strong>
        {% if id == 1 %}
            {_ You are editing the Site Administrator account. _}
        {% else %}
            {% trans "You are editing system content ({category})." category=category_id.title|escape %}
        {% endif %}
    </div>
    <a href="https://zotonic.com/en/latest/user-guide/datamodel.html" target="_blank" rel="noopener noreferrer">
        {_ About system content _} <i class="fa fa-external-link" aria-hidden="true"></i>
    </a>
</div>
