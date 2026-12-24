// SPDX-License-Identifier: Apache-2.0
package main

// What the server roles keep (UAT-26, in `nat` and `dht`) and how the
// publisher's record leaves it (UAT-18, in `dht`). Nothing of the product is
// changed: the disks are searched in the VMs, and QEMU's captures give the
// frame lengths of the DHT connections.

import (
	"fmt"
	"os"
	"path/filepath"
	"strings"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/testnet"
)

// serverNames gives the two chatting clients display names of this run,
// before their stores are made.
func (r *tnRun) serverNames(x, y string) {
	r.names[x], r.names[y] = "nx"+r.nonce, "ny"+r.nonce
}

// serverNeedles are what no server may keep: the texts of the session, both
// fingerprints in every written form (so no record of the pair either) and
// both display names.
func (r *tnRun) serverNeedles(x, y, mark string, fps map[string]string) ([]testnet.Needle, error) {
	out := []testnet.Needle{
		{Label: "a message text of this run", Text: mark},
		{Label: x + "'s message text", Text: "hello from " + x},
		{Label: y + "'s reply", Text: "reply from " + y},
		{Label: x + "'s display name", Text: r.names[x]},
		{Label: y + "'s display name", Text: r.names[y]},
	}
	for _, n := range []string{x, y} {
		f, err := testnet.FingerprintNeedles(n, fps[n])
		if err != nil {
			return nil, err
		}
		out = append(out, f...)
	}
	return out, nil
}

// serverExchange sends the marked texts the search looks for, over the
// session that is open, after both names are shown by their own clients.
func (r *tnRun) serverExchange(x, y string) (string, bool) {
	mark := "srv" + r.nonce
	ok := r.step(x+"'s Settings shows its display name", ownName(r.terms[x], r.names[x])) &&
		r.step(y+"'s Settings shows its display name", ownName(r.terms[y], r.names[y])) &&
		r.exchange("server search: ", mark+" ", x, y, r.terms[y])
	return mark, ok
}

// serverDisk searches one server's disk and journal, and its console.
func (r *tnRun) serverDisk(name, productFile, productText, console string, peers []string, needles []testnet.Needle) bool {
	script, err := testnet.ServerDiskScript("tnctl"+r.nonce, productFile, productText, peers, needles)
	if !r.step(name+": the disk search script", err) ||
		!r.expectCtl(r.clients[name], name+"'s disk and journal hold no payload, fingerprint or name (controls found)",
			script, 0, 2*time.Minute) {
		return false
	}
	raw := strings.ToLower(r.terms[name].Screen.Raw())
	return r.step(name+"'s console holds its own entry line (control)", tnExpectContains(raw, console)) &&
		r.step(name+"'s console holds none of them", consoleLacks(raw, needles))
}

// consoleLacks fails when a text needle is in the (lower-case) console.
func consoleLacks(raw string, needles []testnet.Needle) error {
	for _, n := range needles {
		if !n.Raw && strings.Contains(raw, strings.ToLower(n.Text)) {
			return fmt.Errorf("%s is in the console output", n.Label)
		}
	}
	return nil
}

// relayHoldsNothing: b1 and c1 are connected through r1.
func (r *tnRun) relayHoldsNothing(fps map[string]string) bool {
	mark, ok := r.serverExchange("b1", "c1")
	if !ok {
		return false
	}
	needles, err := r.serverNeedles("b1", "c1", mark, fps)
	peers := []string{tnClientAddr["b1"], tnClientAddr["c1"], testnet.WANPrefix + ".10"}
	return r.step("the relay search's needles", err) &&
		r.serverDisk("r1", "/work/data/relay.key", "", "relay entry:", peers, needles)
}

// dhtServersHoldNothing: u2 and u1 are connected after the churn; s1 is the
// starting node and s2 the other node that kept their records.
func (r *tnRun) dhtServersHoldNothing(fps map[string]string) bool {
	mark, ok := r.serverExchange("u2", "u1")
	if !ok {
		return false
	}
	needles, err := r.serverNeedles("u2", "u1", mark, fps)
	if !r.step("the node search's needles", err) {
		return false
	}
	peers := []string{tnClientAddr["u1"], tnClientAddr["u2"]}
	s1 := r.serverDisk("s1", "/work/data/umbravox.log", "dht.node", "dht bootstrap entry", peers, needles)
	s2 := r.serverDisk("s2", "/work/data/umbravox.log", "settings.findable", "passphrase", peers, needles)
	return s1 && s2
}

// UAT-18 -------------------------------------------------------------------

const (
	tnDHTPort = 7854
	// A frame from this size on carries a record: every other request
	// (ping, find, sample, check, announce) is at most 103 bytes.
	tnRecordFrame = 150
)

// dhtRequests are the requests of a captured link.
func dhtRequests(path string) ([]testnet.Request, error) {
	p, err := testnet.ReadCapture(path)
	if err != nil {
		return nil, err
	}
	return testnet.Requests(p, tnDHTPort)
}

// recordFrames are the record-carrying requests sent from src.
func recordFrames(reqs []testnet.Request, src string) []testnet.Request {
	var out []testnet.Request
	for _, q := range reqs {
		if q.Src == src && q.Size >= tnRecordFrame {
			out = append(out, q)
		}
	}
	return out
}

// noRecordRequests: while the gate holds u1's record back, u1 sends no
// request large enough to carry one, though it does send requests.
func (r *tnRun) noRecordRequests() bool {
	time.Sleep(3 * time.Second)
	reqs, err := dhtRequests(r.linkPath("u1"))
	if !r.step("u1's DHT requests are read from its link", err) {
		return false
	}
	u1 := tnClientAddr["u1"]
	sent := 0
	for _, q := range reqs {
		if q.Src == u1 {
			sent++
		}
	}
	if sent == 0 {
		err = fmt.Errorf("no request of u1 in the capture")
	}
	if !r.step("u1's capture holds its DHT requests (control)", err) {
		return false
	}
	if big := recordFrames(reqs, u1); len(big) != 0 {
		err = fmt.Errorf("record-sized requests while held back: %v", big)
	}
	return r.step("u1 sends no record to any node while its publication is held back", err)
}

// recordWentByStem: after publication every record-sized request of u1 has
// one length, the StemStore; the same record one byte shorter, a plain Store
// (RPC.hs: StemStore adds the hop count), is seen on s1's link between other
// nodes and never leaves u1.
func (r *tnRun) recordWentByStem() bool {
	time.Sleep(45 * time.Second) // the stem's hops and a fail-safe (8-14 s)
	own, err := dhtRequests(r.linkPath("u1"))
	if !r.step("u1's link is read after the publication", err) {
		return false
	}
	other, err := dhtRequests(r.linkPath("s1"))
	if !r.step("s1's link is read after the publication", err) {
		return false
	}
	u1 := tnClientAddr["u1"]
	big := recordFrames(own, u1)
	note := fmt.Sprintf("u1 sent: %v\ns1's link: %v\n", big, other)
	if !r.step("the record frames are written out",
		os.WriteFile(filepath.Join(r.out, "record-requests.txt"), []byte(note), 0o644)) {
		return false
	}
	size, err := oneSize(big)
	if !r.step("every record u1 sends has one length (none one byte shorter or longer)", err) {
		return false
	}
	return r.step("the same record as a plain store, one byte shorter, is sent by another node (control)",
		storedByOthers(other, size-1, u1))
}

// oneSize is the single length of the requests.
func oneSize(reqs []testnet.Request) (int, error) {
	if len(reqs) == 0 {
		return 0, fmt.Errorf("u1 sent no record")
	}
	for _, q := range reqs {
		if q.Size != reqs[0].Size {
			return 0, fmt.Errorf("record requests of different lengths: %v", reqs)
		}
	}
	return reqs[0].Size, nil
}

// storedByOthers fails unless a request of that size, neither from nor to
// the publisher, is in reqs.
func storedByOthers(reqs []testnet.Request, size int, publisher string) error {
	for _, q := range reqs {
		if q.Size == size && q.Src != publisher && q.Dst != publisher {
			return nil
		}
	}
	return fmt.Errorf("no request of %d bytes between other nodes: %v", size, reqs)
}
