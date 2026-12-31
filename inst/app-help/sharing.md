The URL in your browser's address bar is the simulation. Every change you make is encoded into it as you go, so copying the URL at any moment captures the patient, the doses, the events, the graph options and any recovery thresholds you have edited.

## To save or share a simulation

Copy the address bar and paste it into an email, a document, or a teaching handout. Whoever opens it sees the same patient, doses, events, options, thresholds and Drug Library edits you had. The URL is long, because it carries the whole state. A URL that carries doses opens straight onto the simulation, without the startup drug menu. There is a limit: a session with a great many drugs in its dose table can make a URL longer than the server accepts (about 8,000 characters), and such a link would not reopen. The app then says so and leaves the address bar at the plain app address; simulate fewer drugs to get a link again.

A link is plain text that anyone can edit, so the app reads its dose and event tables as it reads what you type: an entry it cannot read (an unknown drug, a unit the drug does not offer, an unreadable time or dose, an unknown event) is left out, and the app says so. Check the tables before relying on a link that did not come from you.

The URL also carries the patient's covariates and regimen. The app does not send it to other sites when you follow a link out of it, but anyone you give the URL to can read it, as can anything that records your browser history.

## If the connection closes

The server closes a session that has sent nothing for a while, to free it for other users; a tablet or a phone also drops the connection when its screen locks or you switch apps. The page greys out and says the connection closed. **Nothing is lost**, unless the case was already too long to save, in which case the app said so at the time and the card says so again.

A minute or two before that happens, a band appears at the top of the page offering to keep the case open. It sits at the top because at the foot it lay across the Apply and Cancel buttons of a tall dialog; at the top it crosses a dialog's title instead, and on a narrow window its close button, which Cancel does the same job as. Click it and the case stays; the countdown restarts every time you use the program at all, so it only ever appears when nobody has touched it. Leave it alone and the session closes, which is the point: the slot goes back to whoever needs it next.

When a session has closed, the card that appears offers **Reload this case**, which brings everything back: the patient, the doses, the events, the options. stanpumpR also keeps the case in the browser itself, so if you reload the page some other way — the browser's own reload button, closing the tab and opening stanpumpR again — it offers to restore the case you had open. This matters most at stanpumpR.io, which shows the program inside a frame: the address bar there stays at stanpumpr.io whatever you do, so the browser's reload button has nothing to reopen and the case in the browser's own storage is what brings it back.

The kept case is held on your own computer, in the browser's storage for this site, and nowhere else: nothing of a session is kept on the server. It holds the same patient covariates and doses the address bar and your browser history already hold, it is forgotten after twelve hours, and **Start fresh** forgets it at once. Deleting every drug from the dose table forgets it too, so a case you have cleared is not offered back. On a shared workstation, clear the site's data as you would clear its history.

A browser set to refuse storage to a framed site keeps nothing, and then offers nothing: the grey card's **Reload this case** still works, because it reopens the address the frame itself is at.

## Before a new version is installed

Installing a new version of stanpumpR ends every session running at the time, on either of the hosts the program runs on. The case survives — it is kept in the browser, and the card above offers it back — but being cut off in the middle of teaching a case is still an interruption, so a blue band at the top of the page gives warning: *a new version of stanpumpR will be installed in about two hours, which closes open sessions*. When it happens, press **Reload this case** and your work comes back. **Dismiss** puts the band away for that installation; a later one brings it back.

The band promises that only when there is a case to come back. With nothing entered it just says an installation is coming. For a case with too many settings to save it says that too, and offers nothing, because there is nothing to offer: such a case cannot be reopened from a link at all, so it will not survive the installation. What it suggests instead is the one thing that helps — simulating fewer drugs, so the case can be saved.

The band is news rather than something to act on, so the amber band above wins the same place on the page whenever both would appear: that one has a deadline to answer.

The warning is read from a file in stanpumpR's public source repository, which the page looks at every few minutes, so that announcing an installation does not itself need one. The request carries no cookie and no referrer, so nothing of you or your case goes with it; the file is public, and a copy of stanpumpR run anywhere other than the two hosts does not look for it at all. A band left behind by an installation that has been and gone stops appearing after two hours, so a forgotten announcement cannot nag.

For a case you must not lose at all, email it to yourself from the Export panel before you put the tablet down: that email carries the link, and reopens the case months later. The exception is a case the app has already told you is too long to save — there the link in the email is the plain program address and reopens nothing, the email says so, and only the spreadsheet attached beside it records what you entered.

## What is included

- Patient covariates and their units
- The applied dose table (not an unapplied draft)
- The event table
- Graph options and additional plots
- Edited recovery thresholds, including the MAC threshold
- Edits to the Drug Library (concentration units, units, colours, ranges and MEAC), only the rows you changed. Since 2026-11-15: a link made before then opened in the standard library, so a drug switched to ng/mL had its targets and measured levels, typed in ng/mL, read a thousandfold high. A link's edits are held to the Drug Library dialog's own rules, drug by drug: a drug whose edit breaks them opens with its standard entry and the app says so, and that drug's targets, thresholds and measured concentrations, saved in the link's units, are converted to the standard units (since 2026-11-15: until then one such drug dropped every drug's edits, and a target saved as 3000 ng/mL was read as 3000 mcg/mL).
- The time units, time display mode and procedure start

## What is not included

- Which help page you were reading
- The address typed into the Export panel's email

## The URL in an emailed slide

The email that the Export panel sends with the PowerPoint slide includes a link to the same case, so a simulation can be reopened months later and reconstructed. The server builds that link itself, at the address this copy of stanpumpR is configured with, from the settings and tables it has checked. A downloaded file does not carry it.

The link reopens the case only where the case fits in a link. Where it does not (a case too long to save, as above, or a dose table the server could not check), the email links to the plain program address and says in its text that the simulation could not be carried in a link. A copy of stanpumpR configured with no address (`public_url` set to `none`) sends no link at all. In both cases the attached spreadsheet records what was entered. See [Exporting a simulation](help:export).

## Linking to a scenario or a help page

The URL above carries a whole simulation. Two shorter links open the app on something it already knows:

| Link | Opens |
|---|---|
| `https://stanpumpr.io/?scenario=propofol-bolus` | the simulator with that [teaching scenario](help:scenarios/index) loaded, as its **Load** button does; the startup drug menu is skipped |
| `https://stanpumpr.io/?help=models/effect-site` | the Help tab on that page, with an empty simulator behind it |
| `https://stanpumpr.io/?help=scenarios/propofol-bolus` | a scenario's help page, with its Load button |
| `https://stanpumpr.io/?scenario=propofol-bolus&help=scenarios/propofol-bolus` | both: the scenario loaded, and the help open on its page |

The scenario id is the last part of the scenario's page address in this help, and every scenario page shows its own link under the Load button. A help page's id is its file name: `tci`, `models/effect-site`, `drugs/propofol`. A copy of the app served elsewhere takes the same parameters after its own address.

Once the link has opened, the address bar is rewritten into the ordinary long URL, so a reload keeps what was loaded, and your edits are bookmarked as usual.

Put a run of these links on the slides of a lecture, each opening in a new browser tab, and the talk steps from a slide to a live simulation and back without touching the dose table.

## Teaching

Every [teaching scenario](help:scenarios/index) is a simulation you can load, modify, and then share by URL. Build a worked example, copy its URL into your lecture notes, and students open the exact state.
