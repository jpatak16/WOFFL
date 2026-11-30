BEGIN;

SET LOCAL search_path TO public;

CREATE TABLE season_final_placement (
    team_id INTEGER PRIMARY KEY REFERENCES mappings_teams (team_id),
    place INTEGER NOT NULL CHECK (place >= 1),
    tied BOOLEAN NOT NULL DEFAULT FALSE,
    change_date TIMESTAMPTZ(0) NOT NULL
);

CREATE TRIGGER set_change_date
BEFORE INSERT OR UPDATE ON season_final_placement
FOR EACH ROW EXECUTE FUNCTION set_change_date();

COMMIT;