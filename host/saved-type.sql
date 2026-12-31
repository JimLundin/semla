-- The display name itself is already in the version active at this save.
CREATE TABLE IF NOT EXISTS saved_type (
    save INTEGER NOT NULL,
    definition INTEGER NOT NULL,
    slot INTEGER NOT NULL CHECK (slot >= 0),
    target INTEGER NOT NULL REFERENCES handle(id),
    PRIMARY KEY (save, definition, slot),
    FOREIGN KEY (save, definition) REFERENCES saved_root(save, definition)
) STRICT;
