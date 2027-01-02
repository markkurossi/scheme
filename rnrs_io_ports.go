//
// Copyright (c) 2025-2026 Markku Rossi
//
// All rights reserved.
//

package scheme

import (
	"bytes"
	"fmt"
	"io"
	"os"

	"github.com/markkurossi/scheme/types"
)

var fileOptions = map[string]int{
	"no-create":   os.O_CREATE,
	"no-fail":     os.O_EXCL,
	"no-truncate": os.O_TRUNC,
}

func fopts(def int, enumSet Value) (int, error) {
	values, ok := ListValues(enumSet)
	if !ok {
		return 0, fmt.Errorf("invalid file-options: %v", enumSet)
	}
	for _, v := range values {
		sym, ok := v.(*Symbol)
		if !ok {
			return 0, fmt.Errorf("invalid file-options element: %v", v)
		}
		symval, ok := fileOptions[sym.Name]
		if !ok {
			return 0, fmt.Errorf("invalid file-options symbol: %v", sym.Name)
		}
		def &^= symval
	}
	return def, nil
}

// 8.2. Port I/O - (rnrs io ports (6))
var rnrsIOPortsBuiltins = []Builtin{
	{
		Name:   "file-options",
		Args:   []string{"file-option<sym>..."},
		Return: types.Pair,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			var lb ListBuilder
			for _, arg := range args {
				sym, ok := arg.(*Symbol)
				if !ok {
					return nil, fmt.Errorf("not a symbol: %v", arg)
				}
				_, ok = fileOptions[sym.Name]
				if !ok {
					return nil, fmt.Errorf("invalid file-option: %v", sym.Name)
				}
				lb.Add(sym)
			}
			return lb.B(), nil
		},
	},
	{
		Name:   "open-file-input-port",
		Args:   []string{"filename<string>", "[file-options<any>]"},
		Return: types.Port,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			filename, ok := args[0].(String)
			if !ok {
				return nil, fmt.Errorf("invalid filename: %v", args[0])
			}
			flags := os.O_RDONLY
			var err error
			if len(args) == 2 {
				flags, err = fopts(flags, args[1])
				if err != nil {
					return nil, err
				}
			}
			f, err := scm.Params.FS.OpenFile(string(filename), flags, 0644)
			if err != nil {
				return nil, err
			}
			return NewPort(string(filename), f), nil
		},
	},
	{
		Name:   "open-file-output-port",
		Args:   []string{"filename<string>", "[file-options<any>]"},
		Return: types.Port,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			filename, ok := args[0].(String)
			if !ok {
				return nil, fmt.Errorf("invalid filename: %v", args[0])
			}
			flags := os.O_WRONLY
			var err error
			if len(args) == 2 {
				flags, err = fopts(flags, args[1])
				if err != nil {
					return nil, err
				}
			}
			f, err := scm.Params.FS.OpenFile(string(filename), flags, 0644)
			if err != nil {
				return nil, err
			}
			return NewPort(string(filename), f), nil
		},
	},
	{
		Name:   "open-file-input/output-port",
		Args:   []string{"filename<string>", "[file-options<any>]"},
		Return: types.Port,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			filename, ok := args[0].(String)
			if !ok {
				return nil, fmt.Errorf("invalid filename: %v", args[0])
			}
			flags := os.O_RDWR
			var err error
			if len(args) == 2 {
				flags, err = fopts(flags, args[1])
				if err != nil {
					return nil, err
				}
			}
			f, err := scm.Params.FS.OpenFile(string(filename), flags, 0644)
			if err != nil {
				return nil, err
			}
			return NewPort(string(filename), f), nil
		},
	},
	{
		Name:   "open-string-input-port",
		Args:   []string{"string"},
		Return: types.Port,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			str, ok := args[0].(String)
			if !ok {
				return nil, fmt.Errorf("invalid string: %v", args[0])
			}
			buf := bytes.NewBuffer([]byte(str))

			return NewPort("", buf), nil
		},
	},
	{
		Name:   "get-line",
		Args:   []string{"port"},
		Return: types.Any,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			port, ok := args[0].(*Port)
			if !ok {
				return nil, fmt.Errorf("invalid port: %v", args[0])
			}
			var result []byte
			var buf [1]byte
			for {
				_, err := port.Read(buf[:])
				if err != nil {
					if err == io.EOF {
						return EOF, nil
					}
					return nil, err
				}
				if buf[0] == '\n' {
					break
				}
				result = append(result, buf[0])
			}
			return String(result), nil
		},
	},
	{
		Name:   "get-datum",
		Args:   []string{"port"},
		Return: types.Any,
		Native: func(scm *Scheme, args []Value) (Value, error) {
			port, ok := args[0].(*Port)
			if !ok {
				return nil, fmt.Errorf("invalid port: %v", args[0])
			}
			return port.Sexpr()
		},
	},
}
