//
// Copyright (c) 2023-2026 Markku Rossi
//
// All rights reserved.
//

package scheme

import (
	"fmt"
	"io"
	"path"

	"github.com/markkurossi/scheme/types"
)

// (rnrs base)
var loadBuiltins = []Builtin{
	{
		Name:   "scheme::load",
		PartOf: "load",
		Args:   []string{"caller<string>", "filename<string>"},
		Return: types.Any,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			caller, ok := args[0].(String)
			if !ok {
				return nil, fmt.Errorf("invalid caller: %v", args[0])
			}
			f, ok := args[1].(String)
			if !ok {
				return nil, fmt.Errorf("invalid filename: %v", args[1])
			}
			file := string(f)
			if !path.IsAbs(file) {
				file = path.Join(path.Dir(string(caller)), file)
			}
			if scm.Params.Verbose() {
				fmt.Printf("load: %v\n", file)
			}
			return scm.LoadFile(file)
		},
	},
	{
		Name:   "scheme::stack-trace",
		PartOf: "load",
		Return: &types.Type{
			Enum: types.EnumPair,
			Car: &types.Type{
				Enum: types.EnumPair,
				Car:  types.String,
				Cdr:  types.InexactInteger,
			},
			Cdr: types.Any,
		},
		Native: func(scm *Scheme, args []Value) (Value, error) {
			var result ListBuilder
			for _, frame := range scm.StackTrace() {
				result.Add(NewPair(String(frame.Source),
					MakeNumber(frame.Line)))
			}
			return result.Head, nil
		},
	},
	{
		Name:   "scheme::compile",
		PartOf: "load",
		Args:   []string{"ast<any>", "type-inference<bool>"},
		Return: &types.Type{
			Enum:   types.EnumLambda,
			Return: types.Any,
		},
		Native: func(scm *Scheme, args []Value) (Value, error) {
			lib, ok := args[0].(*Library)
			if !ok {
				return nil, fmt.Errorf("invalid library: %v", args[0])
			}
			inference, ok := args[1].(Boolean)
			if !ok {
				return nil, fmt.Errorf("invalid type-inference: %v", args[1])
			}
			v, err := lib.Compile(bool(inference))
			if err != nil {
				return nil, fmt.Errorf("<<%s", err.Error())
			}
			return v, nil
		},
	},
}

// LoadFile loads and compiles the file.
func (scm *Scheme) LoadFile(file string) (Value, error) {
	in, err := scm.Params.FS.Open(file)
	if err != nil {
		return nil, err
	}
	defer in.Close()
	return scm.Load(file, in)
}

// Load loads and compiles the input.
func (scm *Scheme) Load(source string, in io.Reader) (Value, error) {
	c := NewParser(scm, scm.interactionEnv)

	library, err := c.Parse(source, NewSexprParser(source, in))
	if err != nil {
		return nil, err
	}
	if false {
		fmt.Printf("Code:\n")
		for _, c := range library.Init {
			fmt.Printf("%s\n", c)
		}
	}

	return NewPair(NewSymbol("library"),
		NewPair(library.Name,
			NewPair(library.Exports,
				NewPair(library.Imports,
					NewPair(library, nil))))), nil
}
