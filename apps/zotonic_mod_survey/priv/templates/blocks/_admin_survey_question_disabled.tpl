<div class="checkbox">
    <label>
        <input type="checkbox" id="block-{{ name }}-is_disabled" name="blocks[].is_disabled" value="1" {% if blk.is_disabled %}checked="checked"{% endif %}>
        {_ Disable question _}
        <span class="text-muted">({_ omitted when taking the survey; retained in results and exports _})</span>
    </label>
</div>
