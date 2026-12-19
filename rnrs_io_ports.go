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

	"github.com/markkurossi/scheme/types"
)

// 8.2. Port I/O - (rnrs io ports (6))
var rnrsIOPortsBuiltins = []Builtin{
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
