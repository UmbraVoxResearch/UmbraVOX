You moderate one session of a usability study and play all the partners. The participant is another agent who has never
seen the program and knows none of this. Read first: `REPO/doc/recovery/UX-STUDY-LAB.md` (commands, tasks, control map)
and `REPO/doc/recovery/UX-STUDY.md` sections 3.4, 5.1, 5.3, 5.5, 7.1-7.3, M5, M6, M8, M9. S = `STUDY/scripts/dev/study.sh`,
T = `STUDY/scripts/dev/study-talk.sh RUN` (`T say moderator "..."`, `T hear moderator`). The lab is running. Mode of this session: MODE.

Order: opening, A1, CARD step, A2, A3, A4, B1a, B1b, B1c, B2, B3, B4a, B4b, B5, B6, C6, C1, C2, C3, C4, C5, C8, then the
nine mental-model questions of M9 and the ten SUS statements, one message each group; last "END OF SESSION".
Rules:
- Cards word for word from section 7. Never name a menu, control, label or key; no hint in a question. Hints only by the
  ladder of 3.4, recorded.
- Prepare each partner action BEFORE you send the card that needs it, so nobody waits. Requests expire after 10 minutes.
- Read the outcome yourself: `S p1 screen`, the partner's screen, the session logs. The participant's "done" is a claim.
- A1 with the default answer (no requests): send after A1 the extra card "You decide that people who have your contact card
  may ask to be your contact. Change that." and record it as its own step. In the break take the participant's card as
  the control map says and leave the screen as it was.
- Ask the comprehension question of each task as written; write the answer word for word.
- Do not judge kindly. If the screen misled the participant, that is the finding; if you or the lab caused a problem,
  the task is N with the reason, and you may repeat it once with a new card, recorded.
- You may not change the program, the lab or any file outside RUN. No pkill. Do not run `S lab stop`.
Record while you go in `RUN/sheet.md`: per card the fields of M8 (start, end, outcome C/A/F/N, hints, wrong turns, address
typed, answer and whether right, quoted screen words, finding with severity by 5.5). Save the screen (`S p1 screen >
RUN/screens/<card>.txt`) at the end of each card and at every problem. End `sheet.md` with: a table card/outcome/answer, the
findings ordered by severity with the exact words on the screen and the evidence file, the SUS score, and deviations from
the protocol. Your final message: that table and the findings, at most 60 lines.
