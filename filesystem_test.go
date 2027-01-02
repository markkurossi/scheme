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
	read  bool
	write bool
}{
	{
		mount: "man",
		dir:   "docs",
		read:  true,
		write: true,
	},
	{
		mount: "scheme",
		dir:   "lib",
	},
	{
		mount: "rt",
		dir:   "runtime",
		read:  true,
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
		err = fs.Mount(mount.mount, NewFileMount(root, mount.read, mount.write,
			-1, -1))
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

	// Read tests.

	f, err := fs.Open("man/r6rs.pdf")
	if err != nil {
		t.Fatal(err)
	}
	f.Close()

	file := "scheme/rnrs.scm"
	f, err = fs.Open(file)
	if err == nil {
		t.Errorf("opened non-readable '%v'", file)
		f.Close()
	}

	// Write tests.
	file = "scheme/notes.txt"
	f, err = fs.OpenFile(file, os.O_RDWR|os.O_CREATE, 0644)
	if err == nil {
		t.Errorf("created non-writable '%v'", file)
		f.Close()
	}

	// OpenFile tests.
	file = "/scheme/rnrs.scm"
	f, err = fs.OpenFile(file, os.O_RDONLY, 0644)
	if err == nil {
		t.Errorf("OpenFile opened non-readable '%v'", file)
		f.Close()
	}
	f, err = fs.OpenFile(file, os.O_WRONLY, 0644)
	if err == nil {
		t.Errorf("OpenFile opened non-writable '%v'", file)
		f.Close()
	}
	f, err = fs.OpenFile(file, os.O_RDWR, 0644)
	if err == nil {
		t.Errorf("OpenFile opened non-read-writable '%v'", file)
		f.Close()
	}

	file = "/rt/00-core.scm"
	f, err = fs.OpenFile(file, os.O_RDONLY, 0644)
	if err != nil {
		t.Errorf("OpenFile read-only '%v': %v", file, err)
	}
	f.Close()
	f, err = fs.OpenFile(file, os.O_WRONLY, 0644)
	if err == nil {
		t.Errorf("OpenFile O_WRONLY read-only '%v'", file)
		f.Close()
	}
	f, err = fs.OpenFile(file, os.O_RDWR, 0644)
	if err == nil {
		t.Errorf("OpenFile O_RDWR read-only '%v'", file)
		f.Close()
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

	//
}
