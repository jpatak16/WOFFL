BEGIN;

SET LOCAL search_path TO public;

CREATE TABLE mappings_weeks (
    week_id INTEGER PRIMARY KEY CHECK (week_id >= 1),
    season INTEGER NOT NULL,
    week INTEGER NOT NULL CHECK (week >= 1),
    reg_po TEXT NOT NULL CHECK (reg_po IN ('Regular Season', 'Postseason')),
    start_date DATE NOT NULL,
    end_date DATE NOT NULL CHECK (end_date >= start_date),
    change_date TIMESTAMPTZ(0) NOT NULL,
    UNIQUE (season, week)
);

CREATE TABLE weekly_matchups (
    game_id INTEGER PRIMARY KEY CHECK (game_id <> 0),
    week_id INTEGER NOT NULL REFERENCES mappings_weeks (week_id),
    team_1_id INTEGER NOT NULL REFERENCES mappings_teams (team_id),
    team_2_id INTEGER REFERENCES mappings_teams (team_id),
    team_3_id INTEGER REFERENCES mappings_teams (team_id),
    home_team_id INTEGER REFERENCES mappings_teams (team_id),
    elimination_game BOOLEAN NOT NULL DEFAULT FALSE,
    frb BOOLEAN,
    change_date TIMESTAMPTZ(0) NOT NULL,
    CHECK (
        (game_id > 0 AND team_2_id IS NOT NULL) OR
        (game_id < 0 AND team_2_id IS NULL AND team_3_id IS NULL
         AND home_team_id IS NULL AND NOT elimination_game)
    ),
    CHECK (team_2_id IS NULL OR team_1_id <> team_2_id),
    CHECK (
        team_3_id IS NULL OR
        (team_3_id <> team_1_id AND team_3_id <> team_2_id)
    ),
    CHECK (
        home_team_id IS NULL OR
        home_team_id = team_1_id OR
        (team_2_id IS NOT NULL AND home_team_id = team_2_id) OR
        (team_3_id IS NOT NULL AND home_team_id = team_3_id)
    ),
    CONSTRAINT weekly_matchups_frb_check
    CHECK (
        (team_2_id IS NULL AND team_3_id IS NULL)
        = (frb IS NOT NULL)
    )
);

CREATE TABLE weekly_results (
    weekly_result_id INTEGER GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
    game_id INTEGER NOT NULL REFERENCES weekly_matchups (game_id) CHECK (game_id > 0),
    team_id INTEGER NOT NULL REFERENCES mappings_teams (team_id),
    score NUMERIC(5,2),
    result NUMERIC(2,1) CHECK (result IN (0, 0.5, 1)),
    all_play_wins INTEGER CHECK (all_play_wins >= 0),
    all_play_losses INTEGER CHECK (all_play_losses >= 0),
    all_play_ties INTEGER CHECK (all_play_ties >= 0),
    projected_score NUMERIC(5,2),
    perfect_score NUMERIC(5,2),
    change_date TIMESTAMPTZ(0) NOT NULL,
    UNIQUE (game_id, team_id)
);

CREATE TABLE weekly_sim_results (
    team_id INTEGER NOT NULL REFERENCES mappings_teams (team_id),
    week INTEGER NOT NULL CHECK (week >= 0),
    model_ver INTEGER NOT NULL,
    proj_wins NUMERIC(8,5),
    proj_points NUMERIC(10,5),
    prob_playoffs NUMERIC(11,10) CHECK (prob_playoffs BETWEEN 0 AND 1),
    prob_frb NUMERIC(11,10) CHECK (prob_frb BETWEEN 0 AND 1),
    prob_champ NUMERIC(11,10) CHECK (prob_champ BETWEEN 0 AND 1),
    prob_second NUMERIC(11,10) CHECK (prob_second BETWEEN 0 AND 1),
    prob_third NUMERIC(11,10) CHECK (prob_third BETWEEN 0 AND 1),
    prob_fourth NUMERIC(11,10) CHECK (prob_fourth BETWEEN 0 AND 1),
    prob_fifth NUMERIC(11,10) CHECK (prob_fifth BETWEEN 0 AND 1),
    prob_sixth NUMERIC(11,10) CHECK (prob_sixth BETWEEN 0 AND 1),
    prob_seventh NUMERIC(11,10) CHECK (prob_seventh BETWEEN 0 AND 1),
    prob_eighth NUMERIC(11,10) CHECK (prob_eighth BETWEEN 0 AND 1),
    prob_ninth NUMERIC(11,10) CHECK (prob_ninth BETWEEN 0 AND 1),
    prob_tenth NUMERIC(11,10) CHECK (prob_tenth BETWEEN 0 AND 1),
    prob_eleventh NUMERIC(11,10) CHECK (prob_eleventh BETWEEN 0 AND 1),
    prob_win_next_game NUMERIC(11,10) CHECK (prob_win_next_game BETWEEN 0 AND 1),
    prob_playoffs_given_win NUMERIC(11,10) CHECK (prob_playoffs_given_win BETWEEN 0 AND 1),
    prob_playoffs_given_loss NUMERIC(11,10) CHECK (prob_playoffs_given_loss BETWEEN 0 AND 1),
    prob_frb_given_win NUMERIC(11,10) CHECK (prob_frb_given_win BETWEEN 0 AND 1),
    prob_frb_given_loss NUMERIC(11,10) CHECK (prob_frb_given_loss BETWEEN 0 AND 1),
    change_date TIMESTAMPTZ(0) NOT NULL,
    PRIMARY KEY (team_id, week)
);

CREATE TRIGGER set_change_date
BEFORE INSERT OR UPDATE ON mappings_weeks
FOR EACH ROW EXECUTE FUNCTION set_change_date();

CREATE TRIGGER set_change_date
BEFORE INSERT OR UPDATE ON weekly_matchups
FOR EACH ROW EXECUTE FUNCTION set_change_date();

CREATE TRIGGER set_change_date
BEFORE INSERT OR UPDATE ON weekly_results
FOR EACH ROW EXECUTE FUNCTION set_change_date();

CREATE TRIGGER set_change_date
BEFORE INSERT OR UPDATE ON weekly_sim_results
FOR EACH ROW
EXECUTE FUNCTION set_change_date();

COMMIT;
