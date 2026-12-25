// SPDX-License-Identifier: Apache-2.0
package main

// ./uv vm testnet uat-power (UAT-08): uat-crash's two stages with a power
// cut (an immediate reboot without sync) instead of a kill:
//  1. the requester, after its request arrived and before any answer;
//  2. the accepter as soon as it says "accepted", while the network VM drops
//     the frames, and then the requester.
// The promise checked: what the client has reported is there after the cut.
// Controls of the loss: a file written without sync just before the cut is
// gone, and a rename without a directory sync is undone. Only the guest's
// page cache is lost; what reached the virtual disk survives.

import (
	"fmt"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/testnet"
)

// uatCutWithin is how soon after "accepted" the accepter must be cut: the
// guest's file system commits by itself every few seconds.
const uatCutWithin = 2 * time.Second

func init() {
	tnScenarios["uat-power"] = tnScenario{
		topo: testnet.Topology{
			LANs:    []testnet.LAN{{Name: "a", Index: 1}},
			Clients: []testnet.Client{{Name: "a1", LAN: "a", Host: 10}, {Name: "a2", LAN: "a", Host: 11}},
		},
		clients:  tnPowerClient,
		run:      tnUATPower,
		deadline: 40 * time.Minute,
		reboots:  true,
	}
}

// tnPowerClient is tnAppClient with its data on the disk.
func tnPowerClient(c testnet.Client) testnet.ClientOptions {
	o := tnAppClient(c)
	o.DiskData = true
	return o
}

func tnUATPower(r *tnRun) {
	defer r.dumpScreens()
	if !r.launchAll("a1", "a2") {
		return
	}
	fps, ok := r.fingerprints("a1", "a2")
	if !ok {
		return
	}
	_ = r.powerRequester(fps) && r.powerAccept(fps) && r.crashRecover(fps)
	for _, n := range []string{"a1", "a2"} {
		r.check(n+" rebooted only when the run cut its power", r.clients[n].BootsAsExpected())
	}
}

// The control files, beside the identity store.
const (
	uatUnsynced = "/work/data/.uat-unsynced"
	uatRenamed  = "/work/data/.uat-renamed"
)

// uatPrepareScript leaves a synced file and a synced replacement for it.
// It runs before the product's write: a sync after that write would keep it.
const uatPrepareScript = `[ "$(findmnt -no FSTYPE -T /work/data)" = ext4 ] || ` +
	`{ echo "the data directory is not on the disk"; exit 1; }; ` + "echo old > " + uatRenamed + " && echo new > " + uatRenamed + ".new && sync"

// uatCutLines write one file and rename another, both without any sync.
func uatCutLines(mark string) string {
	return "echo " + mark + " > " + uatUnsynced + "\nmv " + uatRenamed + ".new " + uatRenamed
}

func uatUnsyncedLost(mark string) string {
	return fmt.Sprintf(`[ "$(cat %s 2>/dev/null)" != %s ] || { echo "no loss shown: the unsynced file survived"; exit 1; }`,
		uatUnsynced, mark)
}

const uatRenameLost = `t=$(cat ` + uatRenamed + ` 2>/dev/null); [ "$t" = old ] || ` +
	`{ echo "no rename loss shown: the target reads '$t'"; exit 1; }`

func (r *tnRun) powerPrepare(n string) bool {
	return r.expectCtl(r.clients[n], n+" has a synced control file and its replacement",
		uatPrepareScript, 0, 30*time.Second)
}

// powerCut cuts n's power and reports how long the cut took to be made.
func (r *tnRun) powerCut(n, mark string) (time.Duration, bool) {
	t := r.terms[n]
	took, err := r.clients[n].PowerCut(uatCutLines(mark), t.Screen.Reset, 5*time.Minute)
	return took, r.step(n+" loses power and boots again with a new boot id", err)
}

// powerBack: the loss is shown (both controls are recorded, the run goes on)
// and n's store opens with the same identity.
func (r *tnRun) powerBack(n, mark string, fps map[string]string) bool {
	r.expectCtl(r.clients[n], n+" lost the file written without sync (control)",
		uatUnsyncedLost(mark), 0, 30*time.Second)
	r.expectCtl(r.clients[n], n+" lost the rename without a directory sync (control)",
		uatRenameLost, 0, 30*time.Second)
	return r.step(n+" unlocks its identity store after the power cut", r.terms[n].Startup(tnPass, 3*time.Minute)) &&
		r.sameFingerprint(n, fps[n], "after the power cut")
}

func (r *tnRun) powerRequester(fps map[string]string) bool {
	return r.powerSendThenCut(fps) && r.powerAfterRequester()
}

func (r *tnRun) powerSendThenCut(fps map[string]string) bool {
	card, ok := r.shareCard("a1")
	if !ok || !r.sendRequest("a2", "a1", card, fps) ||
		!r.step("a1 lists the request before the cut (control)", waitIncoming(r.terms["a1"], time.Minute)) ||
		!r.powerPrepare("a2") {
		return false
	}
	mark := "uatcut1" + r.nonce
	_, ok = r.powerCut("a2", mark)
	return ok && r.powerBack("a2", mark, fps)
}

func (r *tnRun) powerAfterRequester() bool {
	const stage = "the requester lost power"
	t1 := r.terms["a1"]
	// a2's reboot closes nothing on the wire: a1 is restarted, which drops
	// the request it holds in memory.
	return r.restartApp("a1", "") &&
		r.step("a1 stored no contact after "+stage, contactsDialog(t1, "Manage Contacts", "No contacts yet.")) &&
		r.stillPending(stage)
}

func (r *tnRun) powerAccept(fps map[string]string) bool {
	mark := "uatcut2" + r.nonce
	return r.step("a2 sends the request again", sendAgain(r.terms["a2"])) &&
		r.step("a1 receives it again", waitIncoming(r.terms["a1"], 4*time.Minute)) &&
		r.powerPrepare("a1") && r.powerPrepare("a2") && r.uatCutLink("a1", "a2") &&
		r.powerAccepter(fps, mark) && r.powerBoth(fps, mark)
}

// powerAccepter accepts and cuts a1's power the moment it says so.
func (r *tnRun) powerAccepter(fps map[string]string, mark string) bool {
	t := r.terms["a1"]
	if !r.step("a1 opens Contact Requests", t.ContactsMenu("Contact Requests")) ||
		!r.step("a1 views the request", t.Press("Contact Requests", "View 1")) ||
		!r.step("a1's request shows a2's full fingerprint",
			showsFingerprint(t, "Contact Request", "Fingerprint:", fps["a2"])) ||
		!r.step("a1 accepts while the frames are cut", t.Press("Contact Request", "Accept")) ||
		!r.step("a1 reports waiting for a2's app",
			t.WaitText(tnSaysWaiting(shortOf(fps["a2"])), 30*time.Second)) {
		return false
	}
	took, ok := r.powerCut("a1", mark)
	return ok && r.step("a1 was cut within 2 s of reporting the acceptance", within(took, uatCutWithin))
}

func within(took, limit time.Duration) error {
	if took > limit {
		return fmt.Errorf("the cut took %s: too late to show a loss", took)
	}
	return nil
}

func (r *tnRun) powerBoth(fps map[string]string, mark string) bool {
	if !r.uatDroppedFromFirst("a1's frames to a2 were dropped (control)") ||
		!r.step("a2 was not told of the acceptance",
			tnExpectLacks(r.terms["a2"].Screen.Text(), "Your request was accepted")) {
		return false
	}
	_, ok := r.powerCut("a2", mark)
	return ok && r.uatUncutLink() && r.powerAfterAccept(fps, mark)
}

func (r *tnRun) powerAfterAccept(fps map[string]string, mark string) bool {
	const stage = "both lost power during the acceptance"
	return r.powerBack("a1", mark, fps) && r.powerBack("a2", mark, fps) &&
		r.step("the accepted contact is there on a1 after the power cut",
			contactShows(r.terms["a1"], uatAccepted)) &&
		r.step("a1 lists exactly one contact after "+stage, listsOneContact(r.terms["a1"], fps["a2"])) &&
		r.stillPending(stage)
}
