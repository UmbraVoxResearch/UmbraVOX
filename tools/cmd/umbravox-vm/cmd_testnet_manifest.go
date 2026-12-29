// SPDX-License-Identifier: Apache-2.0
package main

// The `manifest` scenario (UAT-21): a signed list of starting nodes is made
// with the installed `umbravox bootstrap` and imported through the menus
// (TUI/BootstrapScreen.hs, BootstrapImport.hs). Every "not contacted" is a
// packet count on the network VM whose control is the later non-zero count.

import (
	"encoding/base64"
	"fmt"
	"regexp"
	"strings"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/testnet"
)

const (
	dialChain = "dialer"

	bootMain     = "Bootstrap Peers and Relays"
	bootPreview  = "Import List"
	bootRefused  = "Not Imported"
	bootLists    = "Bootstrap Lists"
	bootList     = "Bootstrap List"
	bootImport   = "Paste a bootstrap link."
	bootAddNode  = "host:port#key"
	diagnostics  = "Network Diagnostics"
	badSignature = "The signature does not match."
)

// tnManifestClient: s1 and s3 are bootstrap nodes from boot; s2 gets s1's
// entry and u1 nothing, and the scenario starts both.
func tnManifestClient(c testnet.Client) testnet.ClientOptions {
	if c.Name == "s1" || c.Name == "s3" {
		return tnBootstrapNode(c)
	}
	o := tnAppClient(c)
	o.Config["dht"] = "on"
	o.StartApp = false
	return o
}

// manifests are the links of the run: a names s1; next (the same signer,
// sequence 2) and foreign (another signer) name s3.
type manifests struct{ a, next, foreign string }

func tnManifest(r *tnRun) {
	defer r.dumpScreens()
	lists, entry3, ok := r.manifestNodes()
	if !ok || !r.manifestStart() {
		return
	}
	if !r.listImported(lists.a) || !r.badListsRefused(lists) {
		return
	}
	if !r.listSurvivesRestart() {
		return
	}
	_ = r.manualNode(entry3) && r.routesDown()
}

// listImported: the preview, an import that starts nothing, then the join.
func (r *tnRun) listImported(link string) bool {
	return r.previewNeedsConsent(link) && r.importStartsNothing(link) && r.joinedThroughList()
}

// manifestNodes brings up s1, the findable s2 that knows it, and s3, and
// signs the three lists on s1 with the installed package.
func (r *tnRun) manifestNodes() (manifests, string, bool) {
	var m manifests
	entry1, ok1 := r.nodeEntry("s1")
	entry3, ok3 := r.nodeEntry("s3")
	if !ok1 || !ok3 || !r.findableThrough("s2", entry1) {
		return m, "", false
	}
	m, ok := r.signLists(entry1, entry3)
	return m, entry3, ok
}

// nodeEntry launches a bootstrap node and reads the entry it shows.
func (r *tnRun) nodeEntry(n string) (string, bool) {
	if !r.launch(n) {
		return "", false
	}
	e, err := r.readEntry(n, 0)
	return e, r.step(n+" shows its DHT bootstrap entry", err)
}

// findableThrough starts n with the node of entry and switches it findable.
func (r *tnRun) findableThrough(n, entry string) bool {
	return r.expectCtl(r.clients[n], n+" starts with s1 as its bootstrap node",
		"conf_set dht_bootstrap '"+entry+"'\napp_start", 0, 30*time.Second) &&
		r.launch(n) && r.makeFindable(n)
}

func (r *tnRun) signLists(entry1, entry3 string) (manifests, bool) {
	a, okA := r.signList("a", 1, entry1)
	next, okN := r.signList("a", 2, entry3)
	foreign, okF := r.signList("b", 1, entry3)
	return manifests{a, next, foreign}, okA && okN && okF
}

var bootstrapLink = regexp.MustCompile(`umbravox://bootstrap#[A-Za-z0-9_-]+`)

// signList signs a list naming entry with signer key on s1.
func (r *tnRun) signList(key string, seq int, entry string) (string, bool) {
	bin := testnet.Package{Target: r.pkg.Target, Root: r.pkg.RootDir}.Installed() + "/bin/umbravox"
	script := fmt.Sprintf(`k=/tmp/signer-%[1]s.key
[ -e $k ] || %[2]s bootstrap keygen --key-file $k || exit 1
printf 'sequence = %[3]d\nlifetime_days = 90\nlabel = uat\npeer = %[4]s uatop\n' > /tmp/list || exit 1
%[2]s bootstrap sign --key-file $k --list /tmp/list`, key, bin, seq, entry)
	rc, out, err := r.clients["s1"].Ctl(script, time.Minute)
	link := bootstrapLink.FindString(out)
	if err == nil && (rc != 0 || link == "") {
		err = fmt.Errorf("exit %d: %s", rc, testnet.LastLines(out, 3))
	}
	return link, r.step(fmt.Sprintf("signer %s signs list %d with the installed package", key, seq), err)
}

// manifestStart: u1 has the DHT on and nothing to start from.
func (r *tnRun) manifestStart() bool {
	script, err := testnet.CounterScript(dialChain, "u1",
		testnet.RuleDial(tnClientAddr["s1"]), testnet.RuleDial(tnClientAddr["s3"]))
	return r.step("the dial counter script", err) &&
		r.expectCtl(r.net, "count u1's dials to s1 and s3", script, 0, 30*time.Second) &&
		r.expectCtl(r.clients["u1"], "u1 starts the client", "app_start", 0, 30*time.Second) &&
		r.launch("u1") &&
		r.step("u1's discovery has no node to start from",
			internetShows(r.terms["u1"], "no other node reached yet", time.Minute))
}

// dials checks which of s1 and s3 u1 has dialled since the counter was set.
func (r *tnRun) dials(name string, s1, s3 bool) bool {
	counts, err := r.dialCounts()
	if err == nil {
		err = dialled(counts, s1, s3)
	}
	return r.step(name, err)
}

// dialCounts are the counters of the two dial rules.
func (r *tnRun) dialCounts() ([]int, error) { return r.ruleCounts(dialChain) }

// ruleCounts are the counters of a chain's rules, in their order.
func (r *tnRun) ruleCounts(chain string) ([]int, error) {
	script, err := testnet.CountScript(chain)
	if err != nil {
		return nil, err
	}
	rc, out, err := r.net.Ctl(script, 30*time.Second)
	if err != nil || rc != 0 {
		return nil, fmt.Errorf("nft exit %d: %v", rc, err)
	}
	return testnet.ChainRuleCounts(out)
}

func dialled(counts []int, s1, s3 bool) error {
	if len(counts) != 2 || (counts[0] > 0) != s1 || (counts[1] > 0) != s3 {
		return fmt.Errorf("dials to the first and the second: %v, expected %t, %t", counts, s1, s3)
	}
	return nil
}

// internetShows waits until Network Diagnostics (Privacy panel, g) says
// want about Internet discovery.
func internetShows(t *testnet.Term, want string, timeout time.Duration) error {
	deadline := time.Now().Add(timeout)
	for {
		if err := t.OpenPrivacy(); err != nil {
			return err
		}
		if err := t.Type("g"); err != nil {
			return err
		}
		if err := t.WaitModal(diagnostics, "Internet discovery: ", 15*time.Second); err != nil {
			return err
		}
		body, _ := testnet.ModalBody(t.Screen.Text(), diagnostics)
		text := strings.Join(body, "\n")
		if err := t.Type(testnet.KeyEsc); err != nil {
			return err
		}
		if strings.Contains(text, want) {
			return nil
		}
		if time.Now().After(deadline) {
			return fmt.Errorf("%q not shown: %q", want, text)
		}
		time.Sleep(10 * time.Second)
	}
}

// openBoot opens Bootstrap Peers and Relays (Privacy panel, b).
func openBoot(t *testnet.Term) error {
	if err := t.OpenPrivacy(); err != nil {
		return err
	}
	if err := t.Type("b"); err != nil {
		return err
	}
	return t.WaitModal(bootMain, "Lists: ", 15*time.Second)
}

// pasteInto pastes value into the prompt titled title and submits it.
func pasteInto(t *testnet.Term, title, value string) error {
	if err := t.WaitText(title, 15*time.Second); err != nil {
		return err
	}
	if err := t.Paste(value); err != nil {
		return err
	}
	t.Settle(3*time.Second, time.Minute)
	return t.Type(testnet.KeyEnter)
}

// offer pastes a link into Import Link and waits for the dialog titled
// title to show want.
func offer(t *testnet.Term, link, title, want string) error {
	if err := openBoot(t); err != nil {
		return err
	}
	if err := t.Press(bootMain, "Import Link"); err != nil {
		return err
	}
	if err := pasteInto(t, bootImport, link); err != nil {
		return err
	}
	return t.WaitModal(title, want, 30*time.Second)
}

// leaveDialog presses Back and closes the main view.
func leaveDialog(t *testnet.Term, title string) error {
	if err := t.Press(title, "Back"); err != nil {
		return err
	}
	if err := t.WaitModal(bootMain, "Lists: ", 15*time.Second); err != nil {
		return err
	}
	return t.Type(testnet.KeyEsc)
}

// holds checks the main view's counts.
func holds(t *testnet.Term, want string) error {
	if err := openBoot(t); err != nil {
		return err
	}
	if err := t.WaitModal(bootMain, want, 15*time.Second); err != nil {
		return err
	}
	return t.Type(testnet.KeyEsc)
}

// listShown is the one stored list as View shows it.
func listShown(t *testnet.Term) (string, error) {
	if err := openBoot(t); err != nil {
		return "", err
	}
	if err := t.Press(bootMain, "Lists"); err != nil {
		return "", err
	}
	if err := t.WaitModal(bootLists, "1. ", 15*time.Second); err != nil {
		return "", err
	}
	if err := t.Press(bootLists, "View 1"); err != nil {
		return "", err
	}
	if err := t.WaitModal(bootList, "[x] 1 Peer", 15*time.Second); err != nil {
		return "", err
	}
	body, _ := testnet.ModalBody(t.Screen.Text(), bootList)
	return strings.Join(body, "\n"), t.Type(testnet.KeyEsc)
}

// previewNeedsConsent: the preview says the signer is new and marks the
// private address, unticked (D22-19); leaving it stores and contacts
// nothing.
func (r *tnRun) previewNeedsConsent(link string) bool {
	t := r.terms["u1"]
	return r.step("u1's preview says the signer is new", offer(t, link, bootPreview, "New signer.")) &&
		r.step("u1's preview shows the private address unticked", t.WaitModal(bootPreview, "[ ] 1 Peer", 5*time.Second)) &&
		r.step("u1's preview marks it as a local network address",
			t.WaitModal(bootPreview, "LOCAL NETWORK", 5*time.Second)) &&
		r.step("u1 leaves the preview", leaveDialog(t, bootPreview)) &&
		r.step("u1 has no list after leaving the preview", holds(t, "Lists: 0   Typed nodes: 0")) &&
		r.dials("u1 has dialled neither node after the preview", false, false)
}

// trust: the preview, the tick and Trust and Import.
func (r *tnRun) trust(link string) bool {
	t := r.terms["u1"]
	return r.step("u1 previews the list again", offer(t, link, bootPreview, "New signer.")) &&
		r.step("u1 ticks the local address", t.Press(bootPreview, "Tick 1")) &&
		r.step("u1's preview shows it ticked", t.WaitModal(bootPreview, "[x] 1 Peer", 15*time.Second)) &&
		r.step("u1 presses Trust and Import", t.Press(bootPreview, "Trust and Import")) &&
		r.step("u1 reports the list imported", t.WaitText("List imported", 30*time.Second)) &&
		r.step("u1 closes the screen", t.Type(testnet.KeyEsc))
}

func (r *tnRun) joinedThroughList() bool {
	t := r.terms["u1"]
	return r.step("u1 joins through s1 and learns s2 from it",
		internetShows(t, "Joined: 2 node(s) known", 5*time.Minute)) &&
		r.step("u1 holds one list", holds(t, "Lists: 1   Typed nodes: 0")) &&
		r.dials("u1 has dialled s1 (counter control) and not s3", true, false)
}

// forge puts the signature of from under the content of into (both links).
func forge(into, from string) (string, error) {
	const head = "umbravox://bootstrap#"
	a, err := base64.RawURLEncoding.DecodeString(strings.TrimPrefix(into, head))
	if err != nil {
		return "", err
	}
	b, err := base64.RawURLEncoding.DecodeString(strings.TrimPrefix(from, head))
	if err != nil || len(a) <= 64 || len(b) <= 64 {
		return "", fmt.Errorf("not two signed lists: %v", err)
	}
	return head + base64.RawURLEncoding.EncodeToString(append(a[:len(a)-64:len(a)-64], b[len(b)-64:]...)), nil
}

// tamper changes one bit of the last signed byte of a link's list.
func tamper(link string) (string, error) {
	const head = "umbravox://bootstrap#"
	a, err := base64.RawURLEncoding.DecodeString(strings.TrimPrefix(link, head))
	if err != nil || len(a) <= 65 {
		return "", fmt.Errorf("not a signed list: %v", err)
	}
	a[len(a)-70] ^= 1
	return head + base64.RawURLEncoding.EncodeToString(a), nil
}

// badListsRefused: with a list stored, a changed list and one under another
// signer's signature are refused and another signer's own list is only
// previewed; the stored list reads as before and s3 is not dialled. The
// unchanged second list is previewed as the control that only the change
// got it refused.
func (r *tnRun) badListsRefused(m manifests) bool {
	t := r.terms["u1"]
	before, err := listShown(t)
	if !r.step("u1's stored list is read", err) {
		return false
	}
	changed, err := tamper(m.next)
	if !r.step("a changed copy of list 2 is made", err) {
		return false
	}
	forged, err := forge(m.next, m.foreign)
	if !r.step("list 2 is put under the other signer's signature", err) {
		return false
	}
	return r.refused("the changed list", changed) && r.refused("the wrongly signed list", forged) &&
		r.onlyPreviewed(m) && r.storedAsBefore(before)
}

// refused: the link is refused for its signature.
func (r *tnRun) refused(what, link string) bool {
	t := r.terms["u1"]
	return r.step("u1 refuses "+what+": the signature does not match", offer(t, link, bootRefused, badSignature)) &&
		r.step("u1 leaves the refusal of "+what, leaveDialog(t, bootRefused))
}

// onlyPreviewed: the unchanged list 2 and the other signer's list, both left
// at the preview.
func (r *tnRun) onlyPreviewed(m manifests) bool {
	t := r.terms["u1"]
	return r.step("the unchanged list 2 is previewed (control)", offer(t, m.next, bootPreview, "Newer list")) &&
		r.step("u1 leaves the preview of list 2", leaveDialog(t, bootPreview)) &&
		r.step("another signer's list is only previewed as a new signer", offer(t, m.foreign, bootPreview, "New signer.")) &&
		r.step("u1 leaves the other signer's preview", leaveDialog(t, bootPreview))
}

func (r *tnRun) storedAsBefore(before string) bool {
	t := r.terms["u1"]
	after, err := listShown(t)
	if err == nil {
		err = tnExpectEqual(after, before)
	}
	return r.step("u1's stored list is unchanged", err) &&
		r.step("u1 still holds one list and no typed node", holds(t, "Lists: 1   Typed nodes: 0")) &&
		r.step("u1 still knows two nodes", internetShows(t, "Joined: 2 node(s) known", time.Minute)) &&
		r.dials("u1 has not dialled s3", true, false)
}

// listSurvivesRestart: the counter starts over, u1 restarts and reaches s1
// again from the saved list alone.
func (r *tnRun) listSurvivesRestart() bool {
	script, err := testnet.CounterScript(dialChain, "u1",
		testnet.RuleDial(tnClientAddr["s1"]), testnet.RuleDial(tnClientAddr["s3"]))
	t := r.terms["u1"]
	return r.step("the dial counter script for the restart", err) &&
		r.expectCtl(r.net, "count u1's dials anew", script, 0, 30*time.Second) &&
		r.restartApp("u1", "") &&
		r.step("u1 joins again through the saved list after the restart",
			internetShows(t, "Joined: 2 node(s) known", 5*time.Minute)) &&
		r.step("u1 still holds the list after the restart", holds(t, "Lists: 1   Typed nodes: 0")) &&
		r.dials("u1 dials s1 again after the restart", true, false)
}

// manualNode: Add Node with s3's entry, at once and after a restart.
func (r *tnRun) manualNode(entry string) bool {
	return r.addNode(entry) && r.typedNodeKept()
}

func (r *tnRun) addNode(entry string) bool {
	t := r.terms["u1"]
	return r.step("u1 opens the bootstrap screen", openBoot(t)) &&
		r.step("u1 presses Add Node", t.Press(bootMain, "Add Node")) &&
		r.step("u1 pastes s3's entry", pasteInto(t, bootAddNode, entry)) &&
		r.step("u1 reports the node added", t.WaitText("Node added", 30*time.Second)) &&
		r.step("u1 closes the screen", t.Type(testnet.KeyEsc)) &&
		r.step("u1 reaches the added node", internetShows(t, "Joined: 3 node(s) known", 5*time.Minute)) &&
		r.dials("u1 dials s3 once it is typed in", true, true)
}

func (r *tnRun) typedNodeKept() bool {
	t := r.terms["u1"]
	return r.restartApp("u1", "") &&
		r.step("u1 keeps the typed node after a restart", holds(t, "Lists: 1   Typed nodes: 1")) &&
		r.step("u1 reaches all three after the restart", internetShows(t, "Joined: 3 node(s) known", 5*time.Minute))
}
