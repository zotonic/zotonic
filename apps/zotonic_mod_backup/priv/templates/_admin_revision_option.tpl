{% if rev.current %}{_ Current _} · {% endif %}{{ rev.created|date:_"j M Y, H:i" }} · v{{ rev.version }} · {{ rev.user_id.title|default:rev.user_name|default:_"Unknown"|escape_check }}
