{% if policy %}
<script nonce="{{ m.req.csp_nonce }}">
window.z_editor_link_policy.configure(JSON.parse("{{ policy|to_json|escapejs }}"), {
    allow: "{{ _"Allow search engines to follow this URL"|escapejs }}",
    scope: "{{ _"Applies to every occurrence of this URL on this page."|escapejs }}",
    status: "{{ _"Link status:"|escapejs }}",
    follow: "{{ _"Follow allowed"|escapejs }}",
    nofollow: "{{ _"Nofollow"|escapejs }}",
    local: "{{ _"Internal or non-web link"|escapejs }}"
});
</script>
{% endif %}
