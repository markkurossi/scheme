//
// Copyright (c) 2025-2026 Markku Rossi
//
// All rights reserved.
//

package scheme

import (
	"fmt"

	"github.com/markkurossi/scheme/types"
)

var rnrsEvalBuiltins = []Builtin{
	{
		Name:   "interaction-environment",
		Return: types.Env,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			return scm.interactionEnv, nil
		},
	},
	{
		Name:   "scheme::eval",
		Args:   []string{"obj", "env"},
		Return: types.Any,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			env, ok := args[1].(*EvalEnv)
			if !ok {
				return nil, fmt.Errorf("invalid environment: %v", args[1])
			}
			parser := NewParser(scm, env)
			lib, err := parser.Parse("{source}",
				NewSexprVender([]Value{args[0]}))
			if err != nil {
				return nil, err
			}

			return lib.Compile(true)
		},
	},
}
