//
// Copyright (c) 2026 Markku Rossi
//
// All rights reserved.
//
// SRFI 98: An interface to access environment variables.
//  - https://srfi.schemers.org/srfi-98/srfi-98.html
//

package scheme

import (
	"fmt"
	"os"
	"strings"

	"github.com/markkurossi/scheme/types"
)

// (srfi 98 (2009 02 16))
var srfi98Builtins = []Builtin{
	{
		Name:   "getenv",
		PartOf: "get-environment-variables",
		Args:   []string{"name<string>"},
		Return: types.Any,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			name, ok := args[0].(String)
			if !ok {
				return nil, fmt.Errorf("invalid variable name: %v", args[0])
			}
			val, found := os.LookupEnv(string(name))
			if !found {
				return Boolean(false), nil
			}
			return String(val), nil
		},
	},
	{
		Name:   "env->alist",
		PartOf: "get-environment-variables",
		Return: types.Pair,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			var result Value
			for _, item := range os.Environ() {
				idx := strings.IndexByte(item, '=')
				if idx >= 0 {
					result = NewPair(
						NewPair(String(item[:idx]), String(item[idx+1:])),
						result)
				}
			}
			return result, nil
		},
	},
}
