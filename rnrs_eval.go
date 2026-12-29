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

// 16. eval - (rnrs eval (6))
var rnrsEvalBuiltins = []Builtin{
	{
		Name:   "interaction-environment",
		Return: types.Env,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			return scm.interactionEnv, nil
		},
	},
	{
		Name:   "scheme::environment",
		PartOf: "environment",
		Args:   []string{"obj..."},
		Return: types.Env,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			return NewEvalEnv(scm), nil
		},
	},
	{
		Name:   "scheme::import-builtins",
		PartOf: "environment",
		Args:   []string{"env", "name<pair>", "[symbols<pair>]"},
		Return: types.Any,
	},
	{
		Name:   "scheme::eval",
		PartOf: "eval",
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

// A.16. eval - (scheme eval (6))
var schemeEvalBuiltins = []Builtin{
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
			for _, macro := range env.macros {
				symbols = append(symbols, macro.Symbol)
			}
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
			macro, ok := args[1].(*Macro)
			if ok {
				env.macros[sym.Name] = macro
				return macro, nil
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
			macro, ok := args[1].(*Macro)
			if ok {
				env.macros[sym.Name] = macro
				return macro, nil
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
			macro, ok := env.macros[sym.Name]
			if ok {
				return macro, nil
			}
			symbol, ok := env.symbols[sym.Name]
			if !ok || symbol.Flags&FlagDefined == 0 {
				return nil, fmt.Errorf("undefined symbol: %v", sym.Name)
			}
			return symbol.Global, nil
		},
	},
	{
		Name:   "symbol-info",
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

			var name Value = Boolean(false)
			var kind Value = Boolean(false)
			var doc Value = Boolean(false)
			var sig Value = Boolean(false)
			var lib Value = Boolean(false)

			macro, ok := env.macros[id.Name]
			if ok {
				name = id
				kind = env.Intern("syntax")
				if len(macro.Comment) > 0 {
					doc = String(macro.Comment)
				}
			} else {
				sym, ok := env.symbols[id.Name]
				if !ok || sym.Flags&FlagDefined == 0 {
					return Boolean(false), nil
				}

				name = sym

				switch v := sym.Global.(type) {
				case *Lambda:
					kind = env.Intern("procedure")
					if len(v.Impl.Doc.Doc) > 0 {
						doc = String(v.Impl.Doc.Doc)
					}
					if len(v.Impl.Doc.Library) > 0 {
						lib = String(v.Impl.Doc.Library)
					}
					sig = String(v.Impl.Signature(false))
				default:
					if sym.Flags&FlagConst != 0 {
						kind = env.Intern("constant")
					} else {
						kind = env.Intern("variable")
					}
					if len(sym.Comment) > 0 {
						doc = String(sym.Comment)
					}
				}
			}
			result.Add(NewPair(env.Intern("name"), name))
			result.Add(NewPair(env.Intern("kind"), kind))
			result.Add(NewPair(env.Intern("doc"), doc))
			result.Add(NewPair(env.Intern("signature"), sig))
			result.Add(NewPair(env.Intern("library"), lib))

			return result.B(), nil
		},
	},
}

func init() {
	const idx = 2
	if rnrsEvalBuiltins[idx].Name != "scheme::import-builtins" {
		panic("rnrsEvalBuiltins - scheme::import-builtins index mismatch")
	}
	rnrsEvalBuiltins[idx].Native =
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

				imports, ok := ListValues(args[2])
				if !ok {
					return nil, fmt.Errorf("invalid imports declaration: %v",
						args[2])
				}
				for _, imp := range imports {
					sym, ok := imp.(*Symbol)
					if !ok {
						return nil, fmt.Errorf("invalid import symbol: %v", imp)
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
						if symbols == nil || symbols[builtin.Name] ||
							symbols[builtin.PartOf] {
							if scm.Params.Verbosity > 0 {
								fmt.Printf("scheme::import-builtin %v %v\n",
									name, builtin.Name)
							}
							env.DefineBuiltin(lib.Name, builtin)
						}
					}
				}
			}
			return nil, nil
		}
}
