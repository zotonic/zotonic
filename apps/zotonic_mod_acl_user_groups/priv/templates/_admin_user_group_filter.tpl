<div class="admin-filter-bar__select">
    <label for="admin-users-group">{_ User group _}</label>
    <select id="admin-users-group" name="user_group" class="form-control">
        <option value="">{_ All user groups _}</option>
        {% for group in m.hierarchy.acl_user_group.tree_flat %}
            {% if group.id.is_visible %}
                <option value="{{ group.id }}" {% if q.user_group == group.id %}selected{% endif %}>{{ group.indent }} {{ group.id.title }}</option>
            {% endif %}
        {% endfor %}
    </select>
</div>
