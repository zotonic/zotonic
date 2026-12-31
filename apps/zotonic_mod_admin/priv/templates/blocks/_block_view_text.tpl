{# Width (style w25 … w75) and background color come from the survey text block. #}
{% with blk.background_color|match:"^#([0-9a-fA-F]{3}){1,2}$" as has_bg %}
{% with blk.style|match:"^w(25|33|50|66|75)$" as has_width %}
{% if blk.style == 'quote' %}
    <blockquote{% if has_bg %} class="block-text-bg" style="--block-text-bg: {{ blk.background_color }}"{% endif %}>
        {{ blk.body|show_media }}
    </blockquote>
{% elseif blk.style == 'aside' %}
    <aside class="block-text block-aside{% if has_bg %} block-text-bg{% endif %}"{% if has_bg %} style="--block-text-bg: {{ blk.background_color }}"{% endif %}>{{ blk.body|show_media }}</aside>
{% else %}
    <div class="block-text{% if has_width %} block-text-{{ blk.style }}{% endif %}{% if has_bg %} block-text-bg{% endif %}"{% if has_bg %} style="--block-text-bg: {{ blk.background_color }}"{% endif %}>{{ blk.body|show_media }}</div>
{% endif %}
{% endwith %}
{% endwith %}
