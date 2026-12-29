//
// Copyright (c) 2026 Markku Rossi
//
// All rights reserved.
//

package scheme

import (
	"bytes"
	"embed"
	"fmt"
	"io"
	"path/filepath"
	"strings"
)

// scmdocs holds scmdoc documentation of builtin functions.
//
//go:embed scmdocs/*.scmdoc
var scmdocs embed.FS

// Scmdoc defines scheme symbol documentation.
type Scmdoc struct {
	Name    string
	Type    string
	Doc     string
	Library string
}

// LoadScmdocs loads Scheme documentation from the directory dir.
func (scm *Scheme) LoadScmdocs(dir string) error {
	entries, err := scmdocs.ReadDir(dir)
	if err != nil {
		return err
	}
	scm.verbosef("scmdocs:\n")
	for idx, entry := range entries {
		name := entry.Name()
		if !strings.HasSuffix(name, ".scmdoc") {
			continue
		}
		file := filepath.Join(dir, name)
		scm.verbosef("%6d : %v\n", idx, file)
		data, err := scmdocs.ReadFile(file)
		if err != nil {
			return err
		}
		docs, err := ParseScmdoc(file, bytes.NewReader(data))
		if err != nil {
			return err
		}
		for name, doc := range docs {
			_, ok := scm.scmdocs[name]
			if ok {
				return fmt.Errorf("documentation for %v already defined", name)
			}
			scm.scmdocs[name] = doc
		}
	}
	return nil
}

// ParseScmdoc parses the Scheme documentation from in.
func ParseScmdoc(source string, in io.Reader) (map[string]Scmdoc, error) {
	sexp := NewSexprParser(source, in)

	result := make(map[string]Scmdoc)

	for {
		v, err := sexp.Next()
		if err == io.EOF {
			return result, nil
		}
		pair, ok := v.(Pair)
		if !ok {
			continue
		}
		list, ok := ListValues(v)
		if !ok {
			continue
		}
		if len(list) < 2 {
			continue
		}
		sym, ok := list[0].(*Symbol)
		if !ok {
			continue
		}
		if len(sym.Comment) == 0 {
			continue
		}
		switch sym.Name {
		case "define":
			name, ok := list[1].(*Symbol)
			if ok {
				err = addDoc(pair.From(), result, name.Name, Scmdoc{
					Name: name.Name,
					Type: "variable",
					Doc:  sym.Comment,
				})
				if err != nil {
					return nil, err
				}
				break
			}
			pair, ok := list[1].(Pair)
			if ok {
				name, ok := pair.Car().(*Symbol)
				if ok {
					err = addDoc(pair.From(), result, name.Name, Scmdoc{
						Name: name.Name,
						Type: "procedure",
						Doc:  sym.Comment,
					})
					if err != nil {
						return nil, err
					}
				}
			}

		case "define-constant":
			name, ok := list[1].(*Symbol)
			if ok {
				err = addDoc(pair.From(), result, name.Name, Scmdoc{
					Name: name.Name,
					Type: "constant",
					Doc:  sym.Comment,
				})
				if err != nil {
					return nil, err
				}
			}
		}
	}
}

func addDoc(loc Point, result map[string]Scmdoc, name string,
	doc Scmdoc) error {

	_, ok := result[name]
	if ok {
		var prefix string
		if loc.Line > 0 {
			prefix = fmt.Sprintf("%v: ", loc.String())
		}
		return fmt.Errorf("%vdocumentation for %v already defined",
			prefix, name)
	}
	result[name] = doc
	return nil
}
