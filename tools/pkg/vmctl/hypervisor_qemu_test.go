// SPDX-License-Identifier: Apache-2.0
package vmctl

import "testing"

func TestQemuDriveSpec(t *testing.T) {
	cases := []struct {
		name string
		d    DiskSpec
		want string
	}{
		{"defaults", DiskSpec{Path: "/d/a.raw", Format: DiskFormatRaw},
			"if=virtio,format=raw,file=/d/a.raw"},
		{"readonly", DiskSpec{Path: "/d/src.ext2", Format: DiskFormatRaw, ReadOnly: true, Interface: "virtio"},
			"if=virtio,format=raw,file=/d/src.ext2,readonly=on"},
		{"discard", DiskSpec{Path: "/d/nix-cache.qcow2", Format: DiskFormatQCOW2, Interface: "virtio", Discard: "unmap"},
			"if=virtio,format=qcow2,file=/d/nix-cache.qcow2,discard=unmap"},
		{"discard+zeroes", DiskSpec{Path: "/d/x.qcow2", Format: DiskFormatQCOW2, Discard: "unmap", DetectZeroes: "unmap"},
			"if=virtio,format=qcow2,file=/d/x.qcow2,discard=unmap,detect-zeroes=unmap"},
	}
	for _, c := range cases {
		if got := qemuDriveSpec(c.d); got != c.want {
			t.Errorf("%s: got %s, want %s", c.name, got, c.want)
		}
	}
}
