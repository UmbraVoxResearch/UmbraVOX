// SPDX-License-Identifier: Apache-2.0
package main

// The study scenario: the lab of the agent usability run
// (doc/recovery/UX-STUDY.md; owner decisions D22-11, D22-44). It is NOT a
// pass/fail scenario of the release candidate: its steps only say that the
// lab was set up and served; what the agents did is in the session logs.
//
// p1 is the participant's station, its client at its first start with no
// identity store. q1 (Dana) and q2 (Sam, and the other partner identities)
// are the partner stations, r1 the lab's relay; all on one LAN. After the
// setup it serves scripts/dev/study.sh until that script's stop or three
// hours.

import (
	"fmt"
	"os"
	"path/filepath"
	"strings"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/testnet"
)

const (
	studyServeFor = 3 * time.Hour
	studyCut      = "studycut"
	studyFromDana = "/root/from-dana.txt"
)

func init() {
	tnScenarios["study"] = tnScenario{
		topo: testnet.Topology{
			LANs: []testnet.LAN{{Name: "a", Index: 1}},
			Clients: []testnet.Client{
				{Name: "p1", LAN: "a", Host: 10}, {Name: "q1", LAN: "a", Host: 11},
				{Name: "q2", LAN: "a", Host: 12}, {Name: "r1", LAN: "a", Host: 20},
			},
		},
		clients: tnStudyClient,
		run:     tnStudy,
		// The participant's link: what it sent before any opt-in (A1).
		links: []string{"p1"},
		// Boot and setup, then studyServeFor.
		deadline: studyServeFor + 30*time.Minute,
	}
}

// tnStudyClient: r1 is the nat scenario's relay; the others are started by
// the scenario once the relay's entry is known. The participant's data
// folder gets the lab's route and nothing else (UX-STUDY 4.4).
func tnStudyClient(c testnet.Client) testnet.ClientOptions {
	if c.Name == "r1" {
		return tnNATClient(c)
	}
	o := tnCountedClient(c)
	if c.Name == "p1" {
		delete(o.Config, "identity_store") // the default: <data>/identity.store
	}
	return o
}

func tnStudy(r *tnRun) {
	defer r.dumpScreens()
	entry, ok := r.relayEntry()
	if !ok {
		return
	}
	for _, n := range []string{"p1", "q1", "q2"} {
		if !r.startUnlaunched(entry, n) {
			return
		}
	}
	if r.studyPartners() {
		r.studyServe()
	}
}

// studyPartners: Dana accepts card requests and her card is in the
// participant's home; Sam is started; the participant's client waits at its
// first prompt.
func (r *tnRun) studyPartners() bool {
	r.names["q1"], r.names["q2"] = "Dana", "Sam"
	if !r.launchAll("q1", "q2") {
		return false
	}
	card, ok := r.shareCard("q1")
	return ok && r.expectCtl(r.clients["p1"], "Dana's card link is in p1's home",
		testnet.StudyWriteScript(studyFromDana, []byte(card+"\n")), 0, time.Minute) &&
		r.step("p1 shows its first start", r.terms["p1"].WaitText(testnet.FirstStartText, 3*time.Minute))
}

func (r *tnRun) studyServe() {
	s := &testnet.StudyServer{
		Dir:    filepath.Join(r.out, "rpc"),
		LogDir: r.out,
		Lab:    r.studyLab,
		Stations: map[string]*testnet.StudyStation{
			"p1": r.studyStation("p1", ""),
			"q1": r.studyStation("q1", "dana"),
			"q2": r.studyStation("q2", "sam"),
		},
	}
	fmt.Printf("study: serving; use scripts/dev/study.sh (session logs under %s)\n", r.out)
	why, err := s.Serve(time.Now().Add(studyServeFor), r.studyAlive)
	r.step("the study lab served until the "+why, err)
}

func (r *tnRun) studyStation(n, persona string) *testnet.StudyStation {
	vm := r.clients[n]
	return &testnet.StudyStation{
		Term:    r.terms[n],
		Partner: persona != "",
		Persona: persona,
		Guest:   func(script string) (string, error) { return studyGuest(vm, script) },
		Exited:  func() string { return appExit(vm) },
	}
}

func studyGuest(vm *testnet.VM, script string) (string, error) {
	rc, out, err := vm.Ctl(script, 3*time.Minute)
	if err == nil && rc != 0 {
		err = fmt.Errorf("exit %d: %s", rc, testnet.LastLines(out, 4))
	}
	return out, err
}

// studyLab cuts or restores the direct path between p1 and q1 (B3: the
// relay is then the only path).
func (r *tnRun) studyLab(action string) error {
	script, err := testnet.UncutScript(studyCut)
	if action == "cut" {
		script, err = testnet.CutScript(studyCut, "p1", tnClientAddr["p1"], "q1", tnClientAddr["q1"])
	}
	if err != nil {
		return err
	}
	_, err = studyGuest(r.net, script)
	return err
}

// studyAlive fails once a VM of the lab has ended (also at the deadline of
// the run and on an interrupt).
func (r *tnRun) studyAlive() error {
	for n, vm := range r.clients {
		if vm.Exited() {
			return fmt.Errorf("the VM %s ended", n)
		}
	}
	if r.net.Exited() {
		return fmt.Errorf("the network VM ended")
	}
	return nil
}

// appExit is the exit status of a client program that has ended, or "".
func appExit(vm *testnet.VM) string {
	b, err := os.ReadFile(filepath.Join(vm.Files.Output, "app-exit"))
	if err != nil {
		return ""
	}
	return strings.TrimSpace(string(b))
}
