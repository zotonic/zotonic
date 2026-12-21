<label for="is_dependent" class="checkbox-inline" title="{_ Delete if no other page is connected to this page. _}">
    <input type="checkbox" id="is_dependent" name="is_dependent" value="1"
           {% if id.is_dependent %}checked{% endif %}
           {% if id == 1 or id.is_protected or not id.is_editable %}disabled{% endif %}>
    {_ Dependent _}
</label>
<label for="is_protected" class="checkbox-inline" title="{_ Protect from deletion _}">
    <input type="checkbox" id="is_protected" name="is_protected" value="1"
           {% if id.is_protected %}checked{% endif %}
           {% if id == 1 or not id.is_editable %}disabled{% endif %}>
    {_ Protect _}
</label>
