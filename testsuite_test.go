//
// Copyright (c) 2022-2026 Markku Rossi
//
// All rights reserved.
//

package scheme

import (
	"os"
	"testing"
)

type logger struct {
	t    *testing.T
	line []byte
}

func newTestScheme(t *testing.T) *Scheme {
	wd, err := os.Getwd()
	if err != nil {
		t.Fatal(err)
	}
	root, err := os.OpenRoot("/")
	if err != nil {
		t.Fatal(err)
	}

	fs := NewFileSystem(wd)
	err = fs.Mount("/", NewFileMount(root, true, true, -1, -1))
	if err != nil {
		t.Fatal(err)
	}

	scm, err := NewWithParams(Params{
		Permissions: PermAll,
		FS:          fs,
	})
	if err != nil {
		t.Fatal(err)
	}
	log := NewPort("logger", &logger{
		t: t,
	})
	scm.Stdout = log
	scm.Stderr = log

	return scm
}

// Write implements io.Writer.
func (l *logger) Write(p []byte) (n int, err error) {
	for _, b := range p {
		if b == '\n' {
			l.t.Log(string(l.line))
			l.line = l.line[:0]
		} else {
			l.line = append(l.line, b)
		}
	}

	return len(p), nil
}

func TestTestsuite(t *testing.T) {
	scm := newTestScheme(t)

	v, err := scm.EvalFile("testdata/test.scm")
	if err != nil {
		t.Fatalf("eval testsuite failed: %v", err)
	}
	b, ok := IsBoolean(v)
	if !ok {
		t.Fatalf("invalid result %v, expected bool", v)
	}
	if !b {
		t.Errorf("testsuite failed")
	}
}
