-- A handle survives renames and edits. Each non-import version points to an
-- immutable body. Its ref leaves refer to handles, never to names or file slots.
CREATE TABLE authored (
    definition INTEGER NOT NULL,
    save INTEGER NOT NULL,
    body TEXT NOT NULL REFERENCES expression(id),
    digest TEXT NOT NULL,
    PRIMARY KEY (definition, save),
    FOREIGN KEY (definition, save) REFERENCES version(definition, save)
) STRICT;

CREATE TABLE authored_target (
    definition INTEGER NOT NULL,
    save INTEGER NOT NULL,
    ordinal INTEGER NOT NULL,
    target INTEGER NOT NULL REFERENCES handle(id),
    PRIMARY KEY (definition, save, ordinal),
    FOREIGN KEY (definition, save) REFERENCES authored(definition, save)
) STRICT;

-- Native modules aren't necessarily editable. Keep their resolved ABI and
-- bodies with the save. An import can refer to one even without a local handle.
CREATE TABLE library_import (
    definition INTEGER NOT NULL,
    save INTEGER NOT NULL,
    name TEXT NOT NULL,
    PRIMARY KEY (definition, save, name),
    FOREIGN KEY (definition, save) REFERENCES version(definition, save)
) STRICT;

CREATE TABLE saved_library (
    save INTEGER NOT NULL REFERENCES save(id),
    name TEXT NOT NULL,
    graph TEXT NOT NULL REFERENCES graph(id),
    implicit INTEGER NOT NULL CHECK (implicit IN (0, 1)),
    PRIMARY KEY (save, name)
) STRICT;

CREATE TABLE graph_save (
    save INTEGER PRIMARY KEY REFERENCES save(id),
    manifest TEXT NOT NULL
) STRICT;

-- Only a derived index. Selecting a root never creates a save.
CREATE TABLE saved_root (
    save INTEGER NOT NULL REFERENCES save(id),
    definition INTEGER NOT NULL REFERENCES handle(id),
    graph TEXT NOT NULL REFERENCES graph(id),
    proof TEXT NOT NULL,
    PRIMARY KEY (save, definition)
) STRICT;

-- Only saves from before this schema may be resolved from their old presentation.
CREATE TABLE legacy_save (save INTEGER PRIMARY KEY REFERENCES save(id)) STRICT;
