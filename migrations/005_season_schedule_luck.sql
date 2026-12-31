BEGIN;

SET LOCAL search_path TO public;

CREATE TABLE season_schedule_luck (
    team_id INTEGER PRIMARY KEY REFERENCES mappings_teams (team_id),
    expected_wins NUMERIC(8,6) NOT NULL,
    win_luck NUMERIC(8,6) NOT NULL,
    win_luck_pctl NUMERIC(7,6) NOT NULL CHECK (win_luck_pctl BETWEEN 0 AND 1),
    min_wins NUMERIC(4,1) NOT NULL,
    max_wins NUMERIC(4,1) NOT NULL,
    expected_pa NUMERIC(12,7) NOT NULL,
    pa_luck NUMERIC(12,7) NOT NULL,
    pa_luck_pctl NUMERIC(7,6) NOT NULL CHECK (pa_luck_pctl BETWEEN 0 AND 1),
    min_pa NUMERIC(8,2) NOT NULL,
    max_pa NUMERIC(8,2) NOT NULL,
    rs_champ_prob NUMERIC(6,5) NOT NULL CHECK (rs_champ_prob BETWEEN 0 AND 1),
    playoff_prob NUMERIC(6,5) NOT NULL CHECK (playoff_prob BETWEEN 0 AND 1),
    bye_prob NUMERIC(6,5) CHECK (bye_prob BETWEEN 0 AND 1),
    expected_finish NUMERIC(7,5) NOT NULL,
    placement_luck NUMERIC(7,5) NOT NULL,
    placement_luck_pctl NUMERIC(7,6) NOT NULL CHECK (placement_luck_pctl BETWEEN 0 AND 1),
    best_finish SMALLINT NOT NULL,
    worst_finish SMALLINT NOT NULL,
    place_1_prob NUMERIC(6,5) NOT NULL CHECK (place_1_prob BETWEEN 0 AND 1),
    place_2_prob NUMERIC(6,5) NOT NULL CHECK (place_2_prob BETWEEN 0 AND 1),
    place_3_prob NUMERIC(6,5) NOT NULL CHECK (place_3_prob BETWEEN 0 AND 1),
    place_4_prob NUMERIC(6,5) NOT NULL CHECK (place_4_prob BETWEEN 0 AND 1),
    place_5_prob NUMERIC(6,5) NOT NULL CHECK (place_5_prob BETWEEN 0 AND 1),
    place_6_prob NUMERIC(6,5) NOT NULL CHECK (place_6_prob BETWEEN 0 AND 1),
    place_7_prob NUMERIC(6,5) NOT NULL CHECK (place_7_prob BETWEEN 0 AND 1),
    place_8_prob NUMERIC(6,5) NOT NULL CHECK (place_8_prob BETWEEN 0 AND 1),
    place_9_prob NUMERIC(6,5) NOT NULL CHECK (place_9_prob BETWEEN 0 AND 1),
    place_10_prob NUMERIC(6,5) NOT NULL CHECK (place_10_prob BETWEEN 0 AND 1),
    place_11_prob NUMERIC(6,5) CHECK (place_11_prob BETWEEN 0 AND 1),
    change_date TIMESTAMPTZ(0) NOT NULL
);

CREATE TRIGGER set_change_date
BEFORE INSERT OR UPDATE ON season_schedule_luck
FOR EACH ROW EXECUTE FUNCTION set_change_date();

COMMIT;