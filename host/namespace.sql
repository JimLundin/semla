-- Only standalone, published snapshots have a separate namespace.
CREATE TABLE revision (
    id INTEGER PRIMARY KEY,
    parent INTEGER REFERENCES revision(id)
) STRICT;

CREATE TABLE binding (
    revision INTEGER NOT NULL REFERENCES revision(id),
    name TEXT NOT NULL,
    graph TEXT NOT NULL REFERENCES graph(id),
    PRIMARY KEY (revision, name)
) STRICT;

PRAGMA application_id = 0x53454D4C;
PRAGMA user_version = 4;
