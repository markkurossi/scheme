//
// Copyright (c) 2022-2026 Markku Rossi
//
// All rights reserved.
//
// The (rnrs programs (6)) library.
//

package scheme

import (
	"os"

	"github.com/markkurossi/scheme/types"
)

// 10. Command-line access and exit values - (rnrs programs (6))
var rnrsProgramsBuiltins = []Builtin{
	{
		Name: "command-line",
		Return: &types.Type{
			Enum: types.EnumPair,
			Car:  types.String,
			Cdr:  types.Any,
		},
		Native: func(scm *Scheme, args []Value) (Value, error) {
			var result ListBuilder
			for _, arg := range os.Args {
				result.Add(String(arg))
			}
			return result.Head, nil
		},
	},
	{
		Name:        "exit",
		Permissions: PermOSExit,
		Args:        []string{"[obj]"},
		Return:      types.Any,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			code := 0
			if len(args) == 1 {
				switch v := args[0].(type) {
				case Int:
					code = int(v)

				case *BigInt:
					code = int(v.I.Int64())

				case Boolean:
					if !v {
						code = 1
					}

				default:
					code = 1
				}
			}
			os.Exit(code)
			return nil, nil
		},
	},
}
