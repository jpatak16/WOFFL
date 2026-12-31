BEGIN;

SET LOCAL search_path TO public;

ALTER TABLE mappings_owners
    RENAME COLUMN change_date TO old_change_date;

ALTER TABLE mappings_owners
    ADD COLUMN owner_headshot TEXT,
    ADD COLUMN change_date TIMESTAMPTZ(0);

ALTER TABLE mappings_owners
    DISABLE TRIGGER set_change_date;

UPDATE mappings_owners
SET change_date = old_change_date;

ALTER TABLE mappings_owners
    DROP COLUMN old_change_date,
    ALTER COLUMN change_date SET NOT NULL;

ALTER TABLE mappings_owners
    ENABLE TRIGGER set_change_date;

CREATE TABLE mappings_pro_teams (
    pro_team_id INTEGER GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
    pro_franchise_id INTEGER NOT NULL,
    espn_pro_team_id INTEGER,
    pro_team_city TEXT,
    pro_team_name TEXT,
    pro_team_abbr TEXT,
    pro_team_logo TEXT,
    pro_team_wordmark TEXT,
    first_season INTEGER NOT NULL,
    last_season INTEGER,
    change_date TIMESTAMPTZ(0) NOT NULL,
    CHECK (last_season >= first_season)
);

CREATE TABLE mappings_lineup_slots (
    lineup_slot_id INTEGER GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
    lineup_slot_name TEXT NOT NULL UNIQUE,
    starter BOOLEAN NOT NULL,
    change_date TIMESTAMPTZ(0) NOT NULL
);

CREATE TABLE season_roster_config (
    season INTEGER NOT NULL,
    lineup_slot_id INTEGER NOT NULL REFERENCES mappings_lineup_slots(lineup_slot_id),
    slot_count INTEGER NOT NULL CHECK (slot_count > 0),
    change_date TIMESTAMPTZ(0) NOT NULL,
    PRIMARY KEY (season, lineup_slot_id)
);

CREATE TABLE mappings_pro_players (
    pro_player_id INTEGER GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
    espn_pro_player_id INTEGER UNIQUE,
    gsis_pro_player_id TEXT UNIQUE,
    player_first_name TEXT,
    player_last_name TEXT,
    player_name TEXT,
    player_type TEXT NOT NULL CHECK (
        player_type IN ('player', 'defense', 'coach')
    ),
    position TEXT,
    birth_date DATE,
    rookie_season INTEGER,
    change_date TIMESTAMPTZ(0) NOT NULL
);

CREATE TABLE pro_players_season_population (
    pro_player_id INTEGER NOT NULL
        REFERENCES mappings_pro_players(pro_player_id),
    season INTEGER NOT NULL,
    player_headshot TEXT,
    change_date TIMESTAMPTZ(0) NOT NULL,
    PRIMARY KEY (pro_player_id, season)
);

CREATE TABLE weekly_players (
    pro_player_id INTEGER NOT NULL
        REFERENCES mappings_pro_players(pro_player_id),
    week_id INTEGER NOT NULL
        REFERENCES mappings_weeks(week_id),
    team_id INTEGER
        REFERENCES mappings_teams(team_id),
    pro_team_id INTEGER
        REFERENCES mappings_pro_teams(pro_team_id),
    opponent_pro_team_id INTEGER
        REFERENCES mappings_pro_teams(pro_team_id),
    home_game BOOLEAN,
    game_status TEXT CHECK (
        game_status IN ('active', 'inactive', 'bye', 'free_agent')
    ),
    eligible_lineup_slots INTEGER[],
    lineup_slot_id INTEGER
        REFERENCES mappings_lineup_slots(lineup_slot_id),
    score NUMERIC(5,2),
    projected_score NUMERIC(5,2),
    change_date TIMESTAMPTZ(0) NOT NULL,
    PRIMARY KEY (pro_player_id, week_id)
);

CREATE TABLE weekly_player_stats (
    pro_player_id INTEGER NOT NULL,
    week_id INTEGER NOT NULL,

    passing_attempts SMALLINT,
    passing_completions SMALLINT,
    passing_yards SMALLINT,
    passing_touchdowns SMALLINT,
    passing_two_point_conversions SMALLINT,
    passing_interceptions SMALLINT,
    passing_interceptions_returned_for_touchdowns SMALLINT,
    passing_first_downs SMALLINT,
    sacks_suffered SMALLINT,

    rushing_attempts SMALLINT,
    rushing_yards SMALLINT,
    rushing_touchdowns SMALLINT,
    rushing_two_point_conversions SMALLINT,
    rushing_first_downs SMALLINT,

    receptions SMALLINT,
    receiving_targets SMALLINT,
    receiving_yards SMALLINT,
    receiving_touchdowns SMALLINT,
    receiving_two_point_conversions SMALLINT,
    receiving_first_downs SMALLINT,

    offensive_fumble_recovery_touchdowns SMALLINT,
    fumbles_lost SMALLINT,
    blocked_kick_return_touchdowns SMALLINT,
    kickoff_return_touchdowns SMALLINT,
    punt_return_touchdowns SMALLINT,
    interception_return_touchdowns SMALLINT,
    defensive_fumble_return_touchdowns SMALLINT,
    defensive_interceptions SMALLINT,
    opponent_fumbles_recovered SMALLINT,
    kicks_blocked SMALLINT,
    safeties SMALLINT,
    one_point_safeties SMALLINT,
    defensive_sacks NUMERIC(5,1),
    fumbles_forced SMALLINT,
    total_tackles SMALLINT,
    stuffs NUMERIC(5,1),
    two_point_returns SMALLINT,

    field_goals_made_60_plus SMALLINT,
    field_goals_made_50_59 SMALLINT,
    field_goals_made_40_49 SMALLINT,
    field_goals_made_0_39 SMALLINT,
    field_goals_missed_60_plus SMALLINT,
    field_goals_missed_50_59 SMALLINT,
    field_goals_missed_40_49 SMALLINT,
    field_goals_missed_0_39 SMALLINT,
    extra_points_made SMALLINT,
    extra_points_missed SMALLINT,

    dst_points_allowed SMALLINT,
    dst_touchdowns_allowed SMALLINT,
    dst_field_goals_allowed SMALLINT,
    dst_yards_allowed SMALLINT,

    coach_points_scored SMALLINT,
    coach_score_margin SMALLINT,
    change_date TIMESTAMPTZ(0) NOT NULL,

    PRIMARY KEY (pro_player_id, week_id),
    FOREIGN KEY (pro_player_id, week_id)
        REFERENCES weekly_players(pro_player_id, week_id)
);

CREATE TABLE season_scoring_settings (
    season INTEGER NOT NULL,
    rule_name TEXT NOT NULL,
    applicability TEXT NOT NULL,
    points NUMERIC,
    change_date TIMESTAMPTZ(0) NOT NULL,
    PRIMARY KEY (season, rule_name, applicability)
);

CREATE TRIGGER set_change_date
    BEFORE INSERT OR UPDATE ON mappings_pro_teams
    FOR EACH ROW
    EXECUTE FUNCTION set_change_date();

CREATE TRIGGER set_change_date
    BEFORE INSERT OR UPDATE ON mappings_lineup_slots
    FOR EACH ROW
    EXECUTE FUNCTION set_change_date();

CREATE TRIGGER set_change_date
    BEFORE INSERT OR UPDATE ON season_roster_config
    FOR EACH ROW
    EXECUTE FUNCTION set_change_date();

CREATE TRIGGER set_change_date
    BEFORE INSERT OR UPDATE ON mappings_pro_players
    FOR EACH ROW
    EXECUTE FUNCTION set_change_date();

CREATE TRIGGER set_change_date
    BEFORE INSERT OR UPDATE ON pro_players_season_population
    FOR EACH ROW
    EXECUTE FUNCTION set_change_date();

CREATE TRIGGER set_change_date
    BEFORE INSERT OR UPDATE ON weekly_players
    FOR EACH ROW
    EXECUTE FUNCTION set_change_date();

CREATE TRIGGER set_change_date
    BEFORE INSERT OR UPDATE ON weekly_player_stats
    FOR EACH ROW
    EXECUTE FUNCTION set_change_date();

CREATE TRIGGER set_change_date
    BEFORE INSERT OR UPDATE ON season_scoring_settings
    FOR EACH ROW
    EXECUTE FUNCTION set_change_date();

COMMIT;