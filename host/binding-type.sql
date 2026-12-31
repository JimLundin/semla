-- Names for printing a product belong to a particular namespace binding.
-- Several bindings of the same graph can spell a type differently.
CREATE TABLE IF NOT EXISTS binding_type (
    revision INTEGER NOT NULL,
    name TEXT NOT NULL,
    slot INTEGER NOT NULL CHECK (slot >= 0),
    spelling TEXT NOT NULL,
    PRIMARY KEY (revision, name, slot),
    FOREIGN KEY (revision, name) REFERENCES binding(revision, name)
) STRICT;
