//
// Copyright (c) 2025-2026 Markku Rossi
//
// All rights reserved.
//

package scheme

import (
	"github.com/markkurossi/scheme/types"
)

var rnrsEvalBuiltins = []Builtin{
	{
		Name:   "interaction-environment",
		Return: types.Pair,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			return NewPair(scm.Intern("env"),
				NewPair(scm.Intern("interaction"), nil)), nil
		},
	},
	{
		Name:   "scheme::eval",
		Args:   []string{"obj", "obj"},
		Return: types.Any,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			parser := NewParser(scm)
			lib, err := parser.Parse("{source}",
				NewSexprVender([]Value{args[0]}))
			if err != nil {
				return nil, err
			}

			return lib.Compile(true)
		},
	},
}
