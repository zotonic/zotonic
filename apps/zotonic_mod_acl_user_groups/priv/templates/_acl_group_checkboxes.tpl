{% for cg in m.hierarchy.acl_user_group.tree_flat %}
    {% if not restricted or cg.id|member:ugs or cg.id|member:available %}
        <div class="checkbox">
            <label>{{ cg.indent }} <input name="{{ field|escape }}" value="{{ cg.id }}" type="checkbox"
                {% if cg.id|member:ugs %}checked{% endif %}> {{ cg.id.title }}</label>
        </div>
    {% endif %}
{% endfor %}
