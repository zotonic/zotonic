{% with terms|default:m.authentication_terms.status as agreement %}
{% if agreement.required %}
<form data-terms-agreement data-token="{{ agreement.token|escape }}">
    <p>{_ To continue, please agree to the updated Terms of Service and Privacy policies. _}</p>
    <ul>
        {% for doc_id in agreement.documents %}
            <li><a href="{{ m.rsc[doc_id].page_url }}" target="_blank" rel="noopener">{{ m.rsc[doc_id].title }}</a></li>
        {% endfor %}
    </ul>
    <p class="checkbox">
        <label><input type="checkbox" name="agree" required> {_ I agree to the Terms of Service and the Privacy policies. _}</label>
    </p>
    <p class="alert alert-danger" data-terms-error role="alert" hidden>{_ Could not save your agreement. Please try again. _}</p>
    <div class="modal-footer">
        <button type="button" class="btn btn-default" data-terms-logoff>{_ Log out _}</button>
        <button type="submit" class="btn btn-primary">{_ Agree and continue _}</button>
    </div>
</form>
{% endif %}
{% endwith %}
