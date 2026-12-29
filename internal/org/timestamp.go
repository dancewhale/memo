package org

import (
	"regexp"
	"strconv"
	"strings"
	"time"
)

// Timestamp is a parsed Org timestamp preserving the raw text.
type Timestamp struct {
	Raw        string    `json:"raw"`
	Active     bool      `json:"active"`
	Year       int       `json:"year"`
	Month      int       `json:"month"`
	Day        int       `json:"day"`
	HasTime    bool      `json:"hasTime"`
	Hour       int       `json:"hour"`
	Minute     int       `json:"minute"`
	HasEndTime bool      `json:"hasEndTime"`
	EndHour    int       `json:"endHour"`
	EndMinute  int       `json:"endMinute"`
	Range      ByteRange `json:"range"`
}

var (
	datePrefixRe = regexp.MustCompile(`^(\d{4})-(\d{2})-(\d{2})`)
	timePartRe   = regexp.MustCompile(`(\d{1,2}):(\d{2})(?:\s*-{1,2}\s*(\d{1,2}):(\d{2}))?`)
	timestampRe  = regexp.MustCompile(`<[^>]+>|\[[^\]]+\]`)
)

// ParseTimestamp parses a single Org timestamp such as
// <2026-12-20 Sun 14:00> or [2026-12-20 Sun]. Range is left zero.
func ParseTimestamp(raw string) (Timestamp, bool) {
	raw = strings.TrimSpace(raw)
	if len(raw) < 2 {
		return Timestamp{}, false
	}
	var active bool
	if strings.HasPrefix(raw, "<") && strings.HasSuffix(raw, ">") {
		active = true
	} else if !(strings.HasPrefix(raw, "[") && strings.HasSuffix(raw, "]")) {
		return Timestamp{}, false
	}
	inner := strings.TrimSpace(raw[1 : len(raw)-1])
	m := datePrefixRe.FindStringSubmatch(inner)
	if m == nil {
		return Timestamp{}, false
	}
	year, _ := strconv.Atoi(m[1])
	month, _ := strconv.Atoi(m[2])
	day, _ := strconv.Atoi(m[3])
	if !validDate(year, month, day) {
		return Timestamp{}, false
	}
	ts := Timestamp{Raw: raw, Active: active, Year: year, Month: month, Day: day}
	rest := inner[len(m[0]):]
	if tm := timePartRe.FindStringSubmatch(rest); tm != nil {
		hour, _ := strconv.Atoi(tm[1])
		minute, _ := strconv.Atoi(tm[2])
		if hour > 23 || minute > 59 {
			return Timestamp{}, false
		}
		ts.HasTime = true
		ts.Hour, ts.Minute = hour, minute
		if tm[3] != "" {
			eh, _ := strconv.Atoi(tm[3])
			em, _ := strconv.Atoi(tm[4])
			if eh > 23 || em > 59 {
				return Timestamp{}, false
			}
			ts.HasEndTime = true
			ts.EndHour, ts.EndMinute = eh, em
		}
	}
	return ts, true
}

func validDate(year, month, day int) bool {
	if month < 1 || month > 12 || day < 1 || day > 31 {
		return false
	}
	t := time.Date(year, time.Month(month), day, 0, 0, 0, 0, time.UTC)
	return t.Year() == year && int(t.Month()) == month && t.Day() == day
}

// findTimestamps locates all Org timestamps in s with byte offsets.
func findTimestamps(s string) []string {
	return timestampRe.FindAllString(s, -1)
}
