package index

import (
	"context"
	"database/sql"
	"encoding/json"
	"fmt"

	_ "modernc.org/sqlite"

	"memo/internal/model"
)

// SQLiteStore is the candidate persistent Store implementation (D126).
type SQLiteStore struct {
	db *sql.DB
}

var sqliteSchema = []string{
	`CREATE TABLE IF NOT EXISTS files (
		id INTEGER PRIMARY KEY AUTOINCREMENT,
		access_path TEXT NOT NULL,
		real_path TEXT NOT NULL UNIQUE,
		content_hash TEXT NOT NULL,
		parser_version INTEGER NOT NULL,
		index_version INTEGER NOT NULL,
		status TEXT NOT NULL,
		stale_reason TEXT NOT NULL DEFAULT ''
	)`,
	`CREATE TABLE IF NOT EXISTS nodes (
		id INTEGER PRIMARY KEY AUTOINCREMENT,
		file_id INTEGER NOT NULL,
		seq INTEGER NOT NULL,
		parent_seq INTEGER NOT NULL,
		level INTEGER NOT NULL,
		title TEXT NOT NULL,
		todo_keyword TEXT NOT NULL,
		todo_start INTEGER NOT NULL DEFAULT 0,
		todo_end INTEGER NOT NULL DEFAULT 0,
		priority TEXT NOT NULL,
		kind TEXT NOT NULL,
		org_id TEXT NOT NULL,
		child_seqs TEXT NOT NULL,
		heading_start INTEGER NOT NULL,
		heading_end INTEGER NOT NULL,
		subtree_start INTEGER NOT NULL,
		subtree_end INTEGER NOT NULL,
		body_start INTEGER NOT NULL,
		body_end INTEGER NOT NULL,
		UNIQUE(file_id, seq)
	)`,
	`CREATE TABLE IF NOT EXISTS node_tags (
		node_id INTEGER NOT NULL,
		position INTEGER NOT NULL,
		tag TEXT NOT NULL
	)`,
	`CREATE TABLE IF NOT EXISTS node_properties (
		node_id INTEGER NOT NULL,
		position INTEGER NOT NULL,
		key TEXT NOT NULL,
		value TEXT NOT NULL
	)`,
	`CREATE TABLE IF NOT EXISTS planning_entries (
		node_id INTEGER NOT NULL,
		kind TEXT NOT NULL,
		position INTEGER NOT NULL,
		raw TEXT NOT NULL,
		active INTEGER NOT NULL,
		year INTEGER NOT NULL,
		month INTEGER NOT NULL,
		day INTEGER NOT NULL,
		has_time INTEGER NOT NULL,
		hour INTEGER NOT NULL,
		minute INTEGER NOT NULL,
		has_end_time INTEGER NOT NULL,
		end_hour INTEGER NOT NULL,
		end_minute INTEGER NOT NULL
	)`,
	`CREATE TABLE IF NOT EXISTS log_events (
		node_id INTEGER NOT NULL,
		seq INTEGER NOT NULL,
		type TEXT NOT NULL,
		occurrence_id TEXT NOT NULL DEFAULT '',
		target_state TEXT NOT NULL,
		from_state TEXT NOT NULL,
		ts_raw TEXT NOT NULL,
		ts_active INTEGER NOT NULL,
		ts_year INTEGER NOT NULL,
		ts_month INTEGER NOT NULL,
		ts_day INTEGER NOT NULL,
		ts_has_time INTEGER NOT NULL,
		ts_hour INTEGER NOT NULL,
		ts_minute INTEGER NOT NULL,
		ts_has_end_time INTEGER NOT NULL,
		ts_end_hour INTEGER NOT NULL,
		ts_end_minute INTEGER NOT NULL,
		has_end_ts INTEGER NOT NULL,
		end_ts_raw TEXT NOT NULL,
		end_ts_active INTEGER NOT NULL,
		end_ts_year INTEGER NOT NULL,
		end_ts_month INTEGER NOT NULL,
		end_ts_day INTEGER NOT NULL,
		end_ts_has_time INTEGER NOT NULL,
		end_ts_hour INTEGER NOT NULL,
		end_ts_minute INTEGER NOT NULL,
		duration TEXT NOT NULL,
		raw TEXT NOT NULL,
		range_start INTEGER NOT NULL,
		range_end INTEGER NOT NULL
	)`,
	`CREATE TABLE IF NOT EXISTS records (
		domain TEXT NOT NULL,
		id TEXT NOT NULL,
		version INTEGER NOT NULL,
		content_hash TEXT NOT NULL,
		data BLOB NOT NULL,
		PRIMARY KEY(domain, id)
	)`,
	`CREATE TABLE IF NOT EXISTS links (
		id INTEGER PRIMARY KEY AUTOINCREMENT,
		file_id INTEGER NOT NULL,
		node_seq INTEGER NOT NULL,
		raw TEXT NOT NULL,
		target TEXT NOT NULL,
		description TEXT NOT NULL,
		protocol TEXT NOT NULL,
		path TEXT NOT NULL,
		target_source TEXT NOT NULL,
		target_id TEXT NOT NULL,
		range_start INTEGER NOT NULL,
		range_end INTEGER NOT NULL
	)`,
}

// NewSQLiteStore opens a SQLite index database and initializes its schema.
func NewSQLiteStore(ctx context.Context, dsn string) (*SQLiteStore, error) {
	db, err := sql.Open("sqlite", dsn)
	if err != nil {
		return nil, err
	}
	db.SetMaxOpenConns(1)
	for _, stmt := range sqliteSchema {
		if _, err := db.ExecContext(ctx, stmt); err != nil {
			db.Close()
			return nil, fmt.Errorf("init schema: %w", err)
		}
	}
	// Additive migration for existing prototype databases.
	if err := ensureLogEventColumns(ctx, db); err != nil {
		db.Close()
		return nil, err
	}
	// The index is rebuildable derived data; NORMAL synchronous reduces fsync
	// cost for per-file commits while keeping crash consistency (D129).
	if _, err := db.ExecContext(ctx, `PRAGMA journal_mode=WAL`); err != nil {
		db.Close()
		return nil, fmt.Errorf("set journal mode: %w", err)
	}
	if _, err := db.ExecContext(ctx, `PRAGMA synchronous=NORMAL`); err != nil {
		db.Close()
		return nil, fmt.Errorf("set pragma: %w", err)
	}
	return &SQLiteStore{db: db}, nil
}

func ensureLogEventColumns(ctx context.Context, db *sql.DB) error {
	rows, err := db.QueryContext(ctx, `PRAGMA table_info(log_events)`)
	if err != nil {
		return fmt.Errorf("inspect log_events schema: %w", err)
	}
	hasOccurrence := false
	for rows.Next() {
		var cid int
		var name, typ string
		var notNull, pk int
		var dflt sql.NullString
		if err := rows.Scan(&cid, &name, &typ, &notNull, &dflt, &pk); err != nil {
			rows.Close()
			return fmt.Errorf("inspect log_events column: %w", err)
		}
		if name == "occurrence_id" {
			hasOccurrence = true
		}
	}
	if err := rows.Err(); err != nil {
		rows.Close()
		return err
	}
	rows.Close()
	if !hasOccurrence {
		if _, err := db.ExecContext(ctx, `ALTER TABLE log_events ADD COLUMN occurrence_id TEXT NOT NULL DEFAULT ''`); err != nil {
			return fmt.Errorf("migrate log_events occurrence_id: %w", err)
		}
	}
	return nil
}

func (s *SQLiteStore) ApplyFile(ctx context.Context, data IndexedFile) (model.File, error) {
	tx, err := s.db.BeginTx(ctx, nil)
	if err != nil {
		return model.File{}, err
	}
	defer tx.Rollback()

	file := data.File
	file.Status = model.StatusIndexed
	file.StaleReason = ""

	var fileID, indexVersion int64
	err = tx.QueryRowContext(ctx, `SELECT id, index_version FROM files WHERE real_path = ?`, file.RealPath).Scan(&fileID, &indexVersion)
	switch {
	case err == sql.ErrNoRows:
		indexVersion = 1
		res, err := tx.ExecContext(ctx, `INSERT INTO files
			(access_path, real_path, content_hash, parser_version, index_version, status, stale_reason)
			VALUES (?, ?, ?, ?, ?, ?, '')`,
			file.AccessPath, file.RealPath, file.ContentHash, file.ParserVersion, indexVersion, string(model.StatusIndexed))
		if err != nil {
			return model.File{}, err
		}
		fileID, err = res.LastInsertId()
		if err != nil {
			return model.File{}, err
		}
	case err != nil:
		return model.File{}, err
	default:
		indexVersion++
		if _, err := tx.ExecContext(ctx, `UPDATE files SET
			access_path = ?, content_hash = ?, parser_version = ?, index_version = ?, status = ?, stale_reason = ''
			WHERE id = ?`,
			file.AccessPath, file.ContentHash, file.ParserVersion, indexVersion, string(model.StatusIndexed), fileID); err != nil {
			return model.File{}, err
		}
		// Remove all previous records for this file.
		rows, err := tx.QueryContext(ctx, `SELECT id FROM nodes WHERE file_id = ?`, fileID)
		if err != nil {
			return model.File{}, err
		}
		var oldNodeIDs []int64
		for rows.Next() {
			var id int64
			if err := rows.Scan(&id); err != nil {
				rows.Close()
				return model.File{}, err
			}
			oldNodeIDs = append(oldNodeIDs, id)
		}
		rows.Close()
		if err := rows.Err(); err != nil {
			return model.File{}, err
		}
		for _, id := range oldNodeIDs {
			for _, table := range []string{"node_tags", "node_properties", "planning_entries", "log_events"} {
				if _, err := tx.ExecContext(ctx, `DELETE FROM `+table+` WHERE node_id = ?`, id); err != nil {
					return model.File{}, err
				}
			}
		}
		if _, err := tx.ExecContext(ctx, `DELETE FROM nodes WHERE file_id = ?`, fileID); err != nil {
			return model.File{}, err
		}
		if _, err := tx.ExecContext(ctx, `DELETE FROM links WHERE file_id = ?`, fileID); err != nil {
			return model.File{}, err
		}
	}
	file.ID = fileID
	file.IndexVersion = indexVersion

	for _, n := range data.Nodes {
		children, err := json.Marshal(n.ChildSeqs)
		if err != nil {
			return model.File{}, err
		}
		res, err := tx.ExecContext(ctx, `INSERT INTO nodes
			(file_id, seq, parent_seq, level, title, todo_keyword, todo_start, todo_end, priority, kind, org_id, child_seqs,
			 heading_start, heading_end, subtree_start, subtree_end, body_start, body_end)
			VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)`,
			fileID, n.Seq, n.ParentSeq, n.Level, n.Title, n.TodoKeyword, n.TodoRange.Start, n.TodoRange.End, n.Priority, n.Kind, n.OrgID, string(children),
			n.HeadingRange.Start, n.HeadingRange.End, n.SubtreeRange.Start, n.SubtreeRange.End,
			n.DirectBodyRange.Start, n.DirectBodyRange.End)
		if err != nil {
			return model.File{}, err
		}
		nodeID, err := res.LastInsertId()
		if err != nil {
			return model.File{}, err
		}
		for pos, tag := range n.Tags {
			if _, err := tx.ExecContext(ctx, `INSERT INTO node_tags (node_id, position, tag) VALUES (?, ?, ?)`, nodeID, pos, tag); err != nil {
				return model.File{}, err
			}
		}
		for pos, p := range n.Properties {
			if _, err := tx.ExecContext(ctx, `INSERT INTO node_properties (node_id, position, key, value) VALUES (?, ?, ?, ?)`, nodeID, pos, p.Key, p.Value); err != nil {
				return model.File{}, err
			}
		}
		for _, entry := range []struct {
			kind string
			ts   []model.Timestamp
		}{{"scheduled", n.Planning.Scheduled}, {"deadline", n.Planning.Deadline}, {"closed", n.Planning.Closed}} {
			for pos, ts := range entry.ts {
				if _, err := tx.ExecContext(ctx, `INSERT INTO planning_entries
					(node_id, kind, position, raw, active, year, month, day, has_time, hour, minute, has_end_time, end_hour, end_minute)
					VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)`,
					nodeID, entry.kind, pos, ts.Raw, boolInt(ts.Active), ts.Year, ts.Month, ts.Day,
					boolInt(ts.HasTime), ts.Hour, ts.Minute, boolInt(ts.HasEndTime), ts.EndHour, ts.EndMinute); err != nil {
					return model.File{}, err
				}
			}
		}
		for _, ev := range n.LogEvents {
			if err := insertLogEvent(ctx, tx, nodeID, ev); err != nil {
				return model.File{}, err
			}
		}
	}

	for _, l := range data.Links {
		res, err := tx.ExecContext(ctx, `INSERT INTO links
			(file_id, node_seq, raw, target, description, protocol, path, target_source, target_id, range_start, range_end)
			VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)`,
			fileID, l.NodeSeq, l.Raw, l.Target, l.Description, l.Protocol, l.Path, l.TargetSource, l.TargetID,
			l.Range.Start, l.Range.End)
		if err != nil {
			return model.File{}, err
		}
		id, err := res.LastInsertId()
		if err != nil {
			return model.File{}, err
		}
		l.ID = id
		l.FileID = fileID
	}
	if err := tx.Commit(); err != nil {
		return model.File{}, err
	}
	return file, nil
}

func insertLogEvent(ctx context.Context, tx *sql.Tx, nodeID int64, ev model.LogEvent) error {
	ts := ev.Timestamp
	var end model.Timestamp
	hasEnd := 0
	if ev.EndTimestamp != nil {
		hasEnd = 1
		end = *ev.EndTimestamp
	}
	_, err := tx.ExecContext(ctx, `INSERT INTO log_events
		(node_id, seq, type, occurrence_id, target_state, from_state,
		 ts_raw, ts_active, ts_year, ts_month, ts_day, ts_has_time, ts_hour, ts_minute, ts_has_end_time, ts_end_hour, ts_end_minute,
		 has_end_ts, end_ts_raw, end_ts_active, end_ts_year, end_ts_month, end_ts_day, end_ts_has_time, end_ts_hour, end_ts_minute,
		 duration, raw, range_start, range_end)
		VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)`,
		nodeID, ev.Seq, ev.Type, ev.OccurrenceID, ev.TargetState, ev.FromState,
		ts.Raw, boolInt(ts.Active), ts.Year, ts.Month, ts.Day, boolInt(ts.HasTime), ts.Hour, ts.Minute, boolInt(ts.HasEndTime), ts.EndHour, ts.EndMinute,
		hasEnd, end.Raw, boolInt(end.Active), end.Year, end.Month, end.Day, boolInt(end.HasTime), end.Hour, end.Minute,
		ev.Duration, ev.Raw, ev.Range.Start, ev.Range.End)
	return err
}

func (s *SQLiteStore) DeleteFile(ctx context.Context, realPath string) error {
	tx, err := s.db.BeginTx(ctx, nil)
	if err != nil {
		return err
	}
	defer tx.Rollback()
	var fileID int64
	err = tx.QueryRowContext(ctx, `SELECT id FROM files WHERE real_path = ?`, realPath).Scan(&fileID)
	if err == sql.ErrNoRows {
		return nil
	}
	if err != nil {
		return err
	}
	rows, err := tx.QueryContext(ctx, `SELECT id FROM nodes WHERE file_id = ?`, fileID)
	if err != nil {
		return err
	}
	var nodeIDs []int64
	for rows.Next() {
		var id int64
		if err := rows.Scan(&id); err != nil {
			rows.Close()
			return err
		}
		nodeIDs = append(nodeIDs, id)
	}
	rows.Close()
	if err := rows.Err(); err != nil {
		return err
	}
	for _, id := range nodeIDs {
		for _, table := range []string{"node_tags", "node_properties", "planning_entries", "log_events"} {
			if _, err := tx.ExecContext(ctx, `DELETE FROM `+table+` WHERE node_id = ?`, id); err != nil {
				return err
			}
		}
	}
	for _, stmt := range []string{
		`DELETE FROM nodes WHERE file_id = ?`,
		`DELETE FROM links WHERE file_id = ?`,
		`DELETE FROM files WHERE id = ?`,
	} {
		if _, err := tx.ExecContext(ctx, stmt, fileID); err != nil {
			return err
		}
	}
	return tx.Commit()
}

func (s *SQLiteStore) MarkStale(ctx context.Context, realPath, accessPath, contentHash, reason string) error {
	if accessPath == "" {
		accessPath = realPath
	}
	tx, err := s.db.BeginTx(ctx, nil)
	if err != nil {
		return err
	}
	defer tx.Rollback()
	res, err := tx.ExecContext(ctx, `UPDATE files SET status = ?, stale_reason = ?,
		content_hash = CASE WHEN content_hash = '' THEN ? ELSE content_hash END,
		access_path = CASE WHEN access_path = '' THEN ? ELSE access_path END
		WHERE real_path = ?`, string(model.StatusStale), reason, contentHash, accessPath, realPath)
	if err != nil {
		return err
	}
	n, _ := res.RowsAffected()
	if n == 0 {
		if _, err := tx.ExecContext(ctx, `INSERT INTO files
			(access_path, real_path, content_hash, parser_version, index_version, status, stale_reason)
			VALUES (?, ?, ?, 0, 0, ?, ?)`,
			accessPath, realPath, contentHash, string(model.StatusStale), reason); err != nil {
			return err
		}
	}
	return tx.Commit()
}

func (s *SQLiteStore) GetFile(ctx context.Context, realPath string) (model.File, bool, error) {
	row := s.db.QueryRowContext(ctx, `SELECT id, access_path, real_path, content_hash, parser_version, index_version, status, stale_reason
		FROM files WHERE real_path = ?`, realPath)
	var f model.File
	var status string
	err := row.Scan(&f.ID, &f.AccessPath, &f.RealPath, &f.ContentHash, &f.ParserVersion, &f.IndexVersion, &status, &f.StaleReason)
	if err == sql.ErrNoRows {
		return model.File{}, false, nil
	}
	if err != nil {
		return model.File{}, false, err
	}
	f.Status = model.Status(status)
	return f, true, nil
}

func (s *SQLiteStore) Files(ctx context.Context) ([]model.File, error) {
	rows, err := s.db.QueryContext(ctx, `SELECT id, access_path, real_path, content_hash, parser_version, index_version, status, stale_reason
		FROM files ORDER BY real_path`)
	if err != nil {
		return nil, err
	}
	defer rows.Close()
	var out []model.File
	for rows.Next() {
		var f model.File
		var status string
		if err := rows.Scan(&f.ID, &f.AccessPath, &f.RealPath, &f.ContentHash, &f.ParserVersion, &f.IndexVersion, &status, &f.StaleReason); err != nil {
			return nil, err
		}
		f.Status = model.Status(status)
		out = append(out, f)
	}
	return out, rows.Err()
}

func (s *SQLiteStore) LoadDataset(ctx context.Context) (*model.Dataset, error) {
	ds := &model.Dataset{Files: []model.File{}, Nodes: []model.Node{}, Links: []model.Link{}, Records: []model.Record{}}
	files, err := s.Files(ctx)
	if err != nil {
		return nil, err
	}
	ds.Files = files

	nodes, err := s.loadNodes(ctx)
	if err != nil {
		return nil, err
	}
	if err := s.attachNodeDetails(ctx, nodes); err != nil {
		return nil, err
	}
	ds.Nodes = nodes

	links, err := s.loadLinks(ctx)
	if err != nil {
		return nil, err
	}
	ds.Links = links

	records, err := s.loadRecords(ctx)
	if err != nil {
		return nil, err
	}
	ds.Records = records
	return ds, nil
}

func (s *SQLiteStore) loadNodes(ctx context.Context) ([]model.Node, error) {
	rows, err := s.db.QueryContext(ctx, `SELECT n.id, n.file_id, n.seq, n.parent_seq, n.level, n.title, n.todo_keyword,
		n.todo_start, n.todo_end, n.priority, n.kind, n.org_id, n.child_seqs,
		n.heading_start, n.heading_end, n.subtree_start, n.subtree_end, n.body_start, n.body_end
		FROM nodes n JOIN files f ON f.id = n.file_id ORDER BY f.real_path, n.seq`)
	if err != nil {
		return nil, err
	}
	defer rows.Close()
	var nodes []model.Node
	for rows.Next() {
		var n model.Node
		var childJSON string
		if err := rows.Scan(&n.ID, &n.FileID, &n.Seq, &n.ParentSeq, &n.Level, &n.Title, &n.TodoKeyword,
			&n.TodoRange.Start, &n.TodoRange.End, &n.Priority, &n.Kind, &n.OrgID, &childJSON,
			&n.HeadingRange.Start, &n.HeadingRange.End, &n.SubtreeRange.Start, &n.SubtreeRange.End,
			&n.DirectBodyRange.Start, &n.DirectBodyRange.End); err != nil {
			return nil, err
		}
		if childJSON != "" {
			_ = json.Unmarshal([]byte(childJSON), &n.ChildSeqs)
		}
		nodes = append(nodes, n)
	}
	return nodes, rows.Err()
}

func (s *SQLiteStore) attachNodeDetails(ctx context.Context, nodes []model.Node) error {
	if len(nodes) == 0 {
		return nil
	}
	indexByID := make(map[int64]int, len(nodes))
	for i := range nodes {
		indexByID[nodes[i].ID] = i
	}
	// Tags
	rows, err := s.db.QueryContext(ctx, `SELECT node_id, tag FROM node_tags ORDER BY node_id, position`)
	if err != nil {
		return err
	}
	for rows.Next() {
		var id int64
		var tag string
		if err := rows.Scan(&id, &tag); err != nil {
			rows.Close()
			return err
		}
		if i, ok := indexByID[id]; ok {
			nodes[i].Tags = append(nodes[i].Tags, tag)
		}
	}
	rows.Close()
	if err := rows.Err(); err != nil {
		return err
	}
	// Properties
	rows, err = s.db.QueryContext(ctx, `SELECT node_id, key, value FROM node_properties ORDER BY node_id, position`)
	if err != nil {
		return err
	}
	for rows.Next() {
		var id int64
		var p model.Property
		if err := rows.Scan(&id, &p.Key, &p.Value); err != nil {
			rows.Close()
			return err
		}
		if i, ok := indexByID[id]; ok {
			nodes[i].Properties = append(nodes[i].Properties, p)
		}
	}
	rows.Close()
	if err := rows.Err(); err != nil {
		return err
	}
	// Planning
	rows, err = s.db.QueryContext(ctx, `SELECT node_id, kind, raw, active, year, month, day, has_time, hour, minute, has_end_time, end_hour, end_minute
		FROM planning_entries ORDER BY node_id, kind, position`)
	if err != nil {
		return err
	}
	for rows.Next() {
		var id int64
		var kind string
		var ts model.Timestamp
		var active, hasTime, hasEndTime int
		if err := rows.Scan(&id, &kind, &ts.Raw, &active, &ts.Year, &ts.Month, &ts.Day, &hasTime, &ts.Hour, &ts.Minute, &hasEndTime, &ts.EndHour, &ts.EndMinute); err != nil {
			rows.Close()
			return err
		}
		ts.Active = active != 0
		ts.HasTime = hasTime != 0
		ts.HasEndTime = hasEndTime != 0
		i, ok := indexByID[id]
		if !ok {
			continue
		}
		switch kind {
		case "scheduled":
			nodes[i].Planning.Scheduled = append(nodes[i].Planning.Scheduled, ts)
		case "deadline":
			nodes[i].Planning.Deadline = append(nodes[i].Planning.Deadline, ts)
		case "closed":
			nodes[i].Planning.Closed = append(nodes[i].Planning.Closed, ts)
		}
	}
	rows.Close()
	if err := rows.Err(); err != nil {
		return err
	}
	// Log events
	rows, err = s.db.QueryContext(ctx, `SELECT node_id, seq, type, occurrence_id, target_state, from_state,
		ts_raw, ts_active, ts_year, ts_month, ts_day, ts_has_time, ts_hour, ts_minute, ts_has_end_time, ts_end_hour, ts_end_minute,
		has_end_ts, end_ts_raw, end_ts_active, end_ts_year, end_ts_month, end_ts_day, end_ts_has_time, end_ts_hour, end_ts_minute,
		duration, raw, range_start, range_end
		FROM log_events ORDER BY node_id, seq`)
	if err != nil {
		return err
	}
	defer rows.Close()
	for rows.Next() {
		var id int64
		var ev model.LogEvent
		var ts, end model.Timestamp
		var tsActive, tsHasTime, tsHasEndTime int
		var hasEndTS, endActive, endHasTime int
		if err := rows.Scan(&id, &ev.Seq, &ev.Type, &ev.OccurrenceID, &ev.TargetState, &ev.FromState,
			&ts.Raw, &tsActive, &ts.Year, &ts.Month, &ts.Day, &tsHasTime, &ts.Hour, &ts.Minute, &tsHasEndTime, &ts.EndHour, &ts.EndMinute,
			&hasEndTS, &end.Raw, &endActive, &end.Year, &end.Month, &end.Day, &endHasTime, &end.Hour, &end.Minute,
			&ev.Duration, &ev.Raw, &ev.Range.Start, &ev.Range.End); err != nil {
			return err
		}
		ts.Active = tsActive != 0
		ts.HasTime = tsHasTime != 0
		ts.HasEndTime = tsHasEndTime != 0
		ev.Timestamp = ts
		if hasEndTS != 0 {
			end.Active = endActive != 0
			end.HasTime = endHasTime != 0
			ev.EndTimestamp = &end
		}
		if i, ok := indexByID[id]; ok {
			nodes[i].LogEvents = append(nodes[i].LogEvents, ev)
		}
	}
	return rows.Err()
}

func (s *SQLiteStore) loadLinks(ctx context.Context) ([]model.Link, error) {
	lrows, err := s.db.QueryContext(ctx, `SELECT l.id, l.file_id, l.node_seq, l.raw, l.target, l.description,
		l.protocol, l.path, l.target_source, l.target_id, l.range_start, l.range_end
		FROM links l JOIN files f ON f.id = l.file_id ORDER BY f.real_path, l.node_seq, l.range_start, l.id`)
	if err != nil {
		return nil, err
	}
	defer lrows.Close()
	links := []model.Link{}
	for lrows.Next() {
		var l model.Link
		if err := lrows.Scan(&l.ID, &l.FileID, &l.NodeSeq, &l.Raw, &l.Target, &l.Description,
			&l.Protocol, &l.Path, &l.TargetSource, &l.TargetID, &l.Range.Start, &l.Range.End); err != nil {
			return nil, err
		}
		links = append(links, l)
	}
	return links, lrows.Err()
}

func (s *SQLiteStore) loadRecords(ctx context.Context) ([]model.Record, error) {
	rrows, err := s.db.QueryContext(ctx, `SELECT domain, id, version, content_hash, data FROM records ORDER BY domain, id`)
	if err != nil {
		return nil, err
	}
	defer rrows.Close()
	records := []model.Record{}
	for rrows.Next() {
		var rec model.Record
		if err := rrows.Scan(&rec.Domain, &rec.ID, &rec.Version, &rec.ContentHash, &rec.Data); err != nil {
			return nil, err
		}
		rec.Data = append([]byte(nil), rec.Data...)
		records = append(records, rec)
	}
	return records, rrows.Err()
}

func (s *SQLiteStore) ApplyRecord(ctx context.Context, rec model.Record) error {
	_, err := s.db.ExecContext(ctx, `INSERT INTO records (domain, id, version, content_hash, data)
		VALUES (?, ?, ?, ?, ?)
		ON CONFLICT(domain, id) DO UPDATE SET version = excluded.version, content_hash = excluded.content_hash, data = excluded.data`,
		rec.Domain, rec.ID, rec.Version, rec.ContentHash, rec.Data)
	return err
}

func (s *SQLiteStore) DeleteRecord(ctx context.Context, domain, id string) error {
	_, err := s.db.ExecContext(ctx, `DELETE FROM records WHERE domain = ? AND id = ?`, domain, id)
	return err
}

func (s *SQLiteStore) GetRecord(ctx context.Context, domain, id string) (model.Record, bool, error) {
	row := s.db.QueryRowContext(ctx, `SELECT version, content_hash, data FROM records WHERE domain = ? AND id = ?`, domain, id)
	var rec model.Record
	rec.Domain, rec.ID = domain, id
	if err := row.Scan(&rec.Version, &rec.ContentHash, &rec.Data); err != nil {
		if err == sql.ErrNoRows {
			return model.Record{}, false, nil
		}
		return model.Record{}, false, err
	}
	rec.Data = append([]byte(nil), rec.Data...)
	return rec, true, nil
}

func (s *SQLiteStore) Close() error {
	return s.db.Close()
}

func boolInt(b bool) int {
	if b {
		return 1
	}
	return 0
}
