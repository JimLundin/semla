-- A whole Semla program. This is what a .semla file is.
--
-- A definition keeps its number for as long as it exists, whatever it is called. Each save writes new versions of the
-- definitions that it changes, and closes the ones before. Nothing is ever overwritten.
--
-- The same tables are in a file and in a database at Turso.

CREATE TABLE semla (format INTEGER NOT NULL) STRICT;
INSERT INTO semla VALUES (1);

CREATE TABLE save (
    id INTEGER PRIMARY KEY,
    -- tells whether a save went in when the answer got lost
    key TEXT NOT NULL UNIQUE,
    at TEXT NOT NULL,
    who TEXT NOT NULL,
    why TEXT NOT NULL
) STRICT;

CREATE TABLE module (
    id INTEGER PRIMARY KEY,
    name TEXT NOT NULL UNIQUE
) STRICT;

CREATE TABLE definition (id INTEGER PRIMARY KEY) STRICT;

CREATE TABLE version (
    definition INTEGER NOT NULL REFERENCES definition(id),
    save INTEGER NOT NULL REFERENCES save(id),
    -- the save that replaced or removed it, or nothing while it counts
    until INTEGER REFERENCES save(id),
    module INTEGER NOT NULL REFERENCES module(id),
    -- only for the order when a module is shown
    place REAL NOT NULL,
    kind TEXT NOT NULL CHECK (kind IN ('import', 'type', 'effect', 'value')),
    name TEXT NOT NULL,
    exported INTEGER NOT NULL CHECK (exported IN (0, 1)),
    -- the empty lines before it
    gap TEXT NOT NULL,
    -- as it was written, with its comments. The names in it are read through its links.
    text TEXT NOT NULL,
    PRIMARY KEY (definition, save),
    CHECK ((kind = 'import') = (name = ''))
) STRICT;

CREATE UNIQUE INDEX name_now ON version(module, name) WHERE until IS NULL AND name <> '';

-- What a name inside a definition stands for. Places are counted in bytes of the text.
CREATE TABLE link (
    definition INTEGER NOT NULL,
    save INTEGER NOT NULL,
    start INTEGER NOT NULL,
    stop INTEGER NOT NULL,
    -- `definition` is the target's own name, `choice` a choice of the target, and `module` a module
    kind TEXT NOT NULL CHECK (kind IN ('definition', 'choice', 'module')),
    target INTEGER REFERENCES definition(id),
    module INTEGER REFERENCES module(id),
    FOREIGN KEY (definition, save) REFERENCES version(definition, save),
    CHECK ((kind = 'module') = (target IS NULL)),
    CHECK ((kind = 'module') = (module IS NOT NULL))
) STRICT;

CREATE INDEX versions_by_save ON version(save);
CREATE INDEX versions_by_end ON version(until);
CREATE INDEX links_of ON link(definition, save);
CREATE INDEX links_to ON link(target);

-- The last save at which the program that starts in a module passed the type checker. It can be thrown away.
CREATE TABLE checked (
    module INTEGER PRIMARY KEY REFERENCES module(id),
    save INTEGER NOT NULL REFERENCES save(id)
) STRICT;

-- What somebody has to say about a definition. An answer has the comment that began it, and can settle it.
CREATE TABLE comment (
    id INTEGER PRIMARY KEY,
    definition INTEGER NOT NULL REFERENCES definition(id),
    -- the save that was read
    save INTEGER NOT NULL REFERENCES save(id),
    answers INTEGER REFERENCES comment(id),
    settles INTEGER NOT NULL CHECK (settles IN (0, 1)),
    at TEXT NOT NULL,
    who TEXT NOT NULL,
    text TEXT NOT NULL,
    CHECK (answers IS NOT NULL OR settles = 0)
) STRICT;

CREATE INDEX comments_on ON comment(definition);
