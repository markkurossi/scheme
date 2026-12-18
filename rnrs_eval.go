//
// Copyright (c) 2025-2026 Markku Rossi
//
// All rights reserved.
//

package scheme

import (
	"fmt"
	"sort"

	"github.com/markkurossi/scheme/types"
)

var rnrsEvalBuiltins = []Builtin{
	{
		Name:   "environment?",
		Args:   []string{"obj"},
		Return: types.Boolean,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			_, ok := args[0].(*EvalEnv)
			return Boolean(ok), nil
		},
	},
	{
		Name:   "interaction-environment",
		Return: types.Env,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			return scm.interactionEnv, nil
		},
	},
	{
		Name: "environment-symbols",
		Args: []string{"env"},
		Return: &types.Type{
			Enum: types.EnumPair,
			Car:  types.Symbol,
			Cdr:  types.Any,
		},
		Native: func(scm *Scheme, args []Value) (Value, error) {
			env, ok := args[0].(*EvalEnv)
			if !ok {
				return nil, fmt.Errorf("invalid environment: %v", args[1])
			}
			var symbols []*Symbol
			for _, sym := range env.symbols {
				symbols = append(symbols, sym)
			}
			sort.Slice(symbols, func(i, j int) bool {
				return symbols[i].Name < symbols[j].Name
			})

			var result ListBuilder
			for _, sym := range symbols {
				result.Add(sym)
			}
			return result.B(), nil
		},
	},
	{
		Name:   "define-top-level-value",
		Args:   []string{"symbol", "obj", "[env]"},
		Return: types.Any,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			sym, ok := args[0].(*Symbol)
			if !ok {
				return nil, fmt.Errorf("not a symbol: %v", args[0])
			}
			env := scm.interactionEnv
			if len(args) > 2 {
				env, ok = args[2].(*EvalEnv)
				if !ok {
					return nil, fmt.Errorf("invalid environment: %v", args[1])
				}
			}
			symbol, ok := env.symbols[sym.Name]
			if !ok {
				symbol = &Symbol{
					Name:  sym.Name,
					Flags: FlagDefined,
				}
				env.symbols[sym.Name] = symbol
			}
			if symbol.Flags&FlagConst != 0 {
				return nil, fmt.Errorf("const symbol %v", sym.Name)
			}
			symbol.Global = args[1]
			if symbol.Global == nil {
				symbol.GlobalType = types.Unspecified
			} else {
				symbol.GlobalType = symbol.Global.Type()
			}
			return symbol.Global, nil
		},
	},
	{
		Name:   "set-top-level-value!",
		Args:   []string{"symbol", "obj", "[env]"},
		Return: types.Any,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			sym, ok := args[0].(*Symbol)
			if !ok {
				return nil, fmt.Errorf("not a symbol: %v", args[0])
			}
			env := scm.interactionEnv
			if len(args) > 2 {
				env, ok = args[2].(*EvalEnv)
				if !ok {
					return nil, fmt.Errorf("invalid environment: %v", args[1])
				}
			}
			symbol, ok := env.symbols[sym.Name]
			if !ok || symbol.Flags&FlagDefined == 0 {
				return nil, fmt.Errorf("undefined symbol: %v", sym.Name)
			}
			if symbol.Flags&FlagConst != 0 {
				return nil, fmt.Errorf("const symbol %v", sym.Name)
			}
			symbol.Global = args[1]
			return symbol.Global, nil
		},
	},
	{
		Name:   "top-level-value",
		Args:   []string{"symbol", "[env]"},
		Return: types.Any,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			sym, ok := args[0].(*Symbol)
			if !ok {
				return nil, fmt.Errorf("not a symbol: %v", args[0])
			}
			env := scm.interactionEnv
			if len(args) > 1 {
				env, ok = args[1].(*EvalEnv)
				if !ok {
					return nil, fmt.Errorf("invalid environment: %v", args[1])
				}
			}
			symbol, ok := env.symbols[sym.Name]
			if !ok || symbol.Flags&FlagDefined == 0 {
				return nil, fmt.Errorf("undefined symbol: %v", sym.Name)
			}
			return symbol.Global, nil
		},
	},
	{
		Name: "symbol-info",
		Description: `
Returns an association list describing the binding of symbol in the
specified evaluation environment.
- symbol must be a symbol.
- environment must be an evaluation environment. If omitted, the
  current interaction environment is used.
- Returns #f if the symbol is not bound in the environment.
- Does not evaluate the binding or invoke procedures.

The function returns An association list containing the following
fields. The returned field value is #f if the field is not available:

Field		Type		Description
name		symbol		Identifier name

kind		symbol		Binding kind: procedure, syntax, variable, parameter,
                        or constant
doc			string		Documentation comment associated with the definition
signature	string		Human-readable calling convention or syntax form
library		string		Originating library, if known
mutable?	boolean		Whether the binding can be modified
`,
		Args:   []string{"symbol", "[env]"},
		Return: types.Any,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			id, ok := args[0].(*Symbol)
			if !ok {
				return nil, fmt.Errorf("not a symbol: %v", args[0])
			}
			env := scm.interactionEnv
			if len(args) > 1 {
				env, ok = args[1].(*EvalEnv)
				if !ok {
					return nil, fmt.Errorf("invalid environment: %v", args[1])
				}
			}

			var result ListBuilder
			_, ok = env.macros[id.Name]
			if ok {
				result.Add(NewPair(env.Intern("name"), id))
				result.Add(NewPair(env.Intern("kind"), env.Intern("syntax")))
			} else {
				sym, ok := env.symbols[id.Name]
				if !ok || sym.Flags&FlagDefined == 0 {
					return Boolean(false), nil
				}

				result.Add(NewPair(env.Intern("name"), sym))

				var kind *Symbol
				switch sym.Global.(type) {
				case *Lambda:
					kind = env.Intern("procedure")
				default:
					if sym.Flags&FlagConst != 0 {
						kind = env.Intern("constant")
					} else {
						kind = env.Intern("variable")
					}
				}
				result.Add(NewPair(env.Intern("kind"), kind))
			}

			return result.B(), nil
		},
	},
}

var schemeEvalBuiltins = []Builtin{
	{
		Name:   "scheme::environment",
		Args:   []string{"obj..."},
		Return: types.Env,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			return NewEvalEnv(), nil
		},
	},
	{
		Name:   "scheme::import-builtins",
		Args:   []string{"env", "name<pair>", "symbols..."},
		Return: types.Any,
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

func init() {
	schemeEvalBuiltins[1].Native =
		func(scm *Scheme, args []Value) (Value, error) {
			env, ok := args[0].(*EvalEnv)
			if !ok {
				return nil, fmt.Errorf("invalid environment: %v", args[1])
			}
			name, ok := ListValues(args[1])
			if !ok {
				return nil, fmt.Errorf("invalid library name: %v", args[1])
			}

			var symbols map[string]bool
			if len(args) > 2 {
				symbols = make(map[string]bool)
				for i := 2; i < len(args); i++ {
					sym, ok := args[i].(*Symbol)
					if !ok {
						return nil, fmt.Errorf("invalid import symbol: %v",
							args[i])
					}
					symbols[sym.Name] = true
				}
			}
			for _, lib := range libraries {
				if !lib.Match(name) {
					continue
				}
				for _, builtins := range lib.Builtins {
					for _, builtin := range builtins {
						if symbols == nil || symbols[builtin.Name] {
							env.DefineBuiltin(builtin)
						}
					}
				}
			}
			return nil, nil
		}
}
