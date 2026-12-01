{% if medium.metadata_stripped %}
    <tr><th>{_ File metadata _}</th><td>{_ Stripped; rendering information preserved _}</td></tr>
{% elseif medium.metadata_stripping == "unsupported" %}
    <tr><th>{_ File metadata _}</th><td>{_ Stripping is not supported for this file type _}</td></tr>
{% endif %}
{% if medium.exif %}
    <tr class="active">
        <th colspan="2">EXIF</th>
    </tr>
    {% for name, value in medium.exif|sort %}
        <tr>
            <th>{{ name|to_binary|replace:"_":" "|capfirst|escape }}</th>
            <td>{{ value|media_exif_value:name|escape }}</td>
        </tr>
    {% endfor %}
{% endif %}

{% if medium.comments %}
    <tr class="active">
        <th colspan="2">{_ Comments _}</th>
    </tr>
    {% for value in medium.comments %}
        <tr>
            <th scope="row">{_ Comment _} {{ forloop.counter }}</th>
            <td class="text-break">{{ value|media_exif_value|escape|linebreaksbr }}</td>
        </tr>
    {% endfor %}
{% endif %}

{% if medium.iptc %}
    <tr class="active">
        <th colspan="2">IPTC</th>
    </tr>
    {% for name, values in medium.iptc|sort %}
        <tr>
            <th scope="row">{_ Dataset _} {{ name|escape }}</th>
            <td class="text-break">
                {% for value in values %}
                    <div>{{ value|media_exif_value|escape|linebreaksbr }}</div>
                {% endfor %}
            </td>
        </tr>
    {% endfor %}
{% endif %}

{% if medium.png_text %}
    <tr class="active">
        <th colspan="2">{_ PNG text _}</th>
    </tr>
    {% for name, entries in medium.png_text|sort %}
        {% for entry in entries %}
            <tr>
                <th scope="row" class="text-break">
                    {{ name|escape }}
                    {% if entry.translated_keyword %}
                        <div class="text-muted">{{ entry.translated_keyword|escape }}</div>
                    {% endif %}
                    {% if entry.language %}
                        <div class="text-muted">{{ entry.language|escape }}</div>
                    {% endif %}
                </th>
                <td class="text-break">{{ entry.text|escape|linebreaksbr }}</td>
            </tr>
        {% endfor %}
    {% endfor %}
{% endif %}

{% with medium.xmp|media_xmp_rows as xmp_rows %}
    {% if xmp_rows %}
        <tr class="active">
            <th colspan="2">XMP</th>
        </tr>
        {% for name, value in xmp_rows %}
            <tr>
                <th scope="row" class="text-break">{{ name|escape }}</th>
                <td class="text-break">{{ value|escape|linebreaksbr }}</td>
            </tr>
        {% endfor %}
    {% endif %}
{% endwith %}

{% if medium.pdf %}
    <tr class="active"><th colspan="2">PDF</th></tr>
    {% for name, value in medium.pdf|sort %}
        <tr><th scope="row">{{ name|escape }}</th><td class="text-break">{{ value|escape|linebreaksbr }}</td></tr>
    {% endfor %}
{% endif %}
