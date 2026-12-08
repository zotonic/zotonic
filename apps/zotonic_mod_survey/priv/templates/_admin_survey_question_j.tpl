{#
    The page jumps are stored as blocks.
    With up to two jumps per block.

    In mod_survey.erl there is a admin_rscform observer which calls
    code in survey_admin.erl to map the jump-conditions to blocks.
#}
<li class="page-jump" id="{{ #j }}">
    <div class="drag-handle" title="{_ Drag to reorder page jumps _}"></div>
    <div class="page-jump-details">
        <div class="page-jump-condition">
            <label for="jump-condition-{{ #j }}">{_ Condition _}</label>
            <input name="jump-condition-{{ #j }}" id="jump-condition-{{ #j }}"
                   class="form-control jump-condition {% if nosubmit %}nosubmit{% endif %}"
                   type="text" placeholder="question == 1" value="{{ condition }}">
        </div>
        <div class="page-jump-destination">
            <label for="jump-target-{{ #j }}">{_ Destination _}</label>
            <div class="page-jump-picker">
                <input name="jump-target-{{ #j }}" id="jump-target-{{ #j }}"
                       class="form-control jump-target {% if nosubmit %}nosubmit{% endif %}"
                       type="text" placeholder="{_ Choose destination _}" value="{{ target }}">
            </div>
        </div>
        <div class="page-jump-actions">
            <a href="#jump-go" class="btn btn-default btn-xs">{_ Go to question _}</a>
            <a href="#jump-delete" class="btn btn-default btn-xs" title="{_ Delete page jump _}">{_ Delete _}</a>
        </div>
    </div>
</li>
