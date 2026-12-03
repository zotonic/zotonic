{% if m.acl.is_admin_editable %}
<div class="widget">
    <h3 class="widget-header">{_ External links _}</h3>
    <div class="widget-content">
        {% wire id="privacy-link-noreferrer" action={config_toggle module="site" key="link_noreferrer"} %}
        <label class="checkbox">
            <input id="privacy-link-noreferrer" type="checkbox" value="1" {% if m.link_policy.noreferrer %}checked{% endif %}>
            {_ Hide referrer information when following external links _}
        </label>
        <p class="help-block">{_ Adds noreferrer to external links in rich text. When disabled, the browser follows the page’s referrer policy. Opener protection remains enabled. _}</p>
        <p class="help-block">{_ This setting takes effect when content is saved or re-sanitized. _}</p>
    </div>
</div>
{% endif %}
