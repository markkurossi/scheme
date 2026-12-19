//
// Copyright (c) 2026 Markku Rossi
//
// All rights reserved.
//

package scheme

import (
	"io"
)

type Scmdoc struct {
	Name string
	Type string
	Doc  string
}

func ParseScmdoc(source string, in io.Reader) (map[string]Scmdoc, error) {
	sexp := NewSexprParser(source, in)

	result := make(map[string]Scmdoc)

	for {
		v, err := sexp.Next()
		if err == io.EOF {
			return result, nil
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
				result[name.Name] = Scmdoc{
					Name: name.Name,
					Type: "variable",
					Doc:  sym.Comment,
				}
				break
			}
			pair, ok := list[1].(Pair)
			if ok {
				name, ok := pair.Car().(*Symbol)
				if ok {
					result[name.Name] = Scmdoc{
						Name: name.Name,
						Type: "procedure",
						Doc:  sym.Comment,
					}
				}
			}

		case "define-constant":
			name, ok := list[1].(*Symbol)
			if ok {
				result[name.Name] = Scmdoc{
					Name: name.Name,
					Type: "constant",
					Doc:  sym.Comment,
				}
			}
		}
	}
}
