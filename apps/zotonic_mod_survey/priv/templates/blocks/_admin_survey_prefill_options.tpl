{# The fields of a person that can be filled in beforehand, see filter_survey_prefill.erl #}
<option value="">{_ Automatic, by question name _}</option>
<option value="none" {% if prefill == "none" %}selected{% endif %}>{_ None _}</option>
{% for group,fields in [
    [_"Person", [
        ["name", _"Full name"], ["name_first", _"First name"], ["name_middle", _"Middle name"],
        ["name_surname_prefix", _"Surname prefix"], ["name_surname", _"Surname"], ["date_start", _"Date of birth"]
    ]],
    [_"Contact", [
        ["email", _"Email address"], ["mail_email", _"Email address for public display"], ["phone", _"Telephone"],
        ["phone_mobile", _"Mobile"], ["phone_alt", _"Alternative telephone"],
        ["phone_emergency", _"Emergency telephone"], ["website", _"Website"]
    ]],
    [_"Visiting address", [
        ["address_street_1", _"Street Line 1"], ["address_street_2", _"Street Line 2"], ["address_postcode", _"Postcode"],
        ["address_city", _"City"], ["address_state", _"State or province"], ["address_country", _"Country"]
    ]],
    [_"Mailing address", [
        ["mail_street_1", _"Street Line 1"], ["mail_street_2", _"Street Line 2"], ["mail_postcode", _"Postcode"],
        ["mail_city", _"City"], ["mail_state", _"State or province"], ["mail_country", _"Country"]
    ]],
    [_"Billing", [
        ["billing_name", _"Name for invoices"], ["billing_email", _"Email address for invoices"],
        ["billing_phone", _"Phone number for invoices"],
        ["billing_street_1", _"Street Line 1"], ["billing_street_2", _"Street Line 2"], ["billing_postcode", _"Postcode"],
        ["billing_city", _"City"], ["billing_state", _"State or province"], ["billing_country", _"Country"]
    ]]
] %}
    <optgroup label="{{ group }}">
        {% for field,label in fields %}
            <option value="{{ field }}" {% if prefill == field %}selected{% endif %}>{{ label }}</option>
        {% endfor %}
    </optgroup>
{% endfor %}
