//
// Copyright (c) 2027 Markku Rossi
//
// All rights reserved.
//

package scheme

import (
	"os"
	"testing"
)

func TestFSRoot(t *testing.T) {
	fs := NewFileSystem("/")

	root, err := os.OpenRoot("/")
	if err != nil {
		t.Fatal(err)
	}

	fs.Mount("", NewFileMount(root, true, true, -1, -1))

	_, path, err := fs.mount("/")
	if err != nil {
		t.Fatal(err)
	}
	if path != "." {
		t.Errorf("invalid path: got '%v', expected ''", path)
	}

	wd, err := fs.Getwd()
	if err != nil {
		t.Fatal(err)
	}
	_, path, err = fs.mount(wd)
	if err != nil {
		t.Fatal(err)
	}
	if path != "." {
		t.Errorf("invalid path: got '%v', expected '%v'", path, wd[1:])
	}
}

var mounts = []struct {
	mount string
	dir   string
}{
	{
		mount: "man",
		dir:   "docs",
	},
	{
		mount: "scheme",
		dir:   "lib",
	},
}

var mountTests = []struct {
	file string
	path string
	err  bool
}{
	{
		file: "scheme/rnrs.scm",
		path: "rnrs.scm",
	},
	{
		file: "man/r6rs.pdf",
		path: "r6rs.pdf",
	},
	{
		file: "lib/rnrs.scm",
		err:  true,
	},
	{
		file: "/etc/passwd",
		err:  true,
	},
}

func TestFSMounts(t *testing.T) {
	fs := NewFileSystem("/")

	for _, mount := range mounts {
		root, err := os.OpenRoot(mount.dir)
		if err != nil {
			t.Fatalf("could not open root %v: %v", mount.dir, err)
		}
		err = fs.Mount(mount.mount, NewFileMount(root, true, true, -1, -1))
		if err != nil {
			t.Fatalf("mount failed: %v", err)
		}
	}

	for _, test := range mountTests {
		_, path, err := fs.mount(test.file)
		if err != nil {
			if !test.err {
				t.Errorf("%v failed: %v", test.file, err)
			}
		} else if test.err {
			t.Errorf("%v succeeded", test.file)
		} else {
			if path != test.path {
				t.Errorf("invalid path: got %v, expected %v", path, test.path)
			}
		}
	}

	// ReadDir tests.

	dir := "/man"
	entries, err := fs.ReadDir(dir)
	if err != nil {
		t.Fatal(err)
	}
	t.Logf("ReadDir(%q)\n", dir)
	for idx, entry := range entries {
		info, err := entry.Info()
		if err != nil {
			t.Fatal(err)
		}
		t.Logf("%v: %v\t%v\n", idx, entry.Name(), info.Size())
	}

	dir = "/"
	entries, err = fs.ReadDir(dir)
	if err != nil {
		t.Fatal(err)
	}
	t.Logf("Readdir(%q)\n", dir)
	for idx, entry := range entries {
		info, err := entry.Info()
		if err != nil {
			t.Fatal(err)
		}
		t.Logf("%v: %v\t%v\n", idx, entry.Name(), info.Size())
	}
}
