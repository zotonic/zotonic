<div class="col-md-12">
    <div class="checkbox">
        <label>
            <input value="1" type="checkbox"
                name="is_feature_show_address"
                {% if id.is_feature_show_address|if_undefined:true %}checked{% endif %}
            />
            {_ Show address on edit page _}
        </label>
    </div>
</div>
<div class="col-md-12">
    <div class="checkbox">
        <label>
            <input value="1" type="checkbox" name="is_feature_prominent_dates"
                {% if id.is_feature_prominent_dates|if_undefined:(m.category[id].is_a.event or m.category[id].is_a.survey) %}checked{% endif %}
            >
            {_ Show dates prominently in Content _}
        </label>
        <p class="help-block">{_ Open the date fields below the title and summary. When off, editors can still expand the dates. _}</p>
    </div>
</div>
