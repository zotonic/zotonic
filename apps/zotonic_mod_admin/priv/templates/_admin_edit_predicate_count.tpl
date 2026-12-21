{% with m.edge.o[id][predicate]|length as count %}{% if count or predicate == `haspart` %}({{ count }}){% endif %}{% endwith %}
