# Help

The shared host serves Help at `help.<domain>`. Access uses the central `app:help` grant. The standard site admin and all-app grants also allow entry. Each account sees only its own records.

## Setup

Generate a fresh 32-byte key with `openssl rand -base64 32` for each environment. Set `HELP_DATA_KEY` in the ignored `apps/help/.env` for local development and as a Fly secret for production. Keep a secure backup separately from the database. Losing the key loses access to stored content. A missing or incorrect key leaves Help unavailable while the other apps can start.

Run `sbt host/run` and open `http://help.localhost:8080`. Run `sbt helpServer/test helpE2e/test` with local Postgres and Playwright Chromium. Database tests skip when Postgres is unavailable.

## Data and reminders

- In Settings → Friends → Add a friend, browsers with a device contact picker offer “Choose from contacts”. The shared `ContactPicker` requests one person's name and phone numbers. Review the fields and choose “Save friend” to store the name and one number. Manual entry is always available.
- The public defaults are four editable groups with four words each. Saved check-ins keep their original words. Cards match a group by position, then fall back to cards for any feeling.
- `Feelings` keeps check-ins fresh. It rotates the opening question, the starter group names (renamed groups keep their names), six words drawn from about 50 per group plus at least one of the person's own, and a reflection question after saving. Choices are seeded by the check-in count and the day, and recent words step aside. "Other words" reshuffles; "My own word" saves any word up to 22 characters. An optional note is kept with the check-in alongside its question.
- The server encrypts each profile, PDF, push endpoint and push signing key with AES-GCM. The server can decrypt them. Account identifiers, random IDs, scheduling timestamps and sizes are visible to the database. The offline cache holds app files only. Downloaded PDFs remain on the device.
- PDFBox extracts short passages on the server from the first ten pages of unlocked PDFs up to 5 MB and 100 pages. Scans need manual highlights. Removing a file removes its linked cards.
- Reminders start off. A single daily time uses the device time zone at setup. Choose open-page reminders or opt into notifications on one device. The shared live channel carries only a daily signal. Web Push sends an empty request to a supported browser push service and the worker displays generic text. A tap opens the daily card. Re-enable on a new device to replace the old destination.
- For a device smoke test, install over HTTPS, allow notifications, choose a time a few minutes ahead, close Help, and tap the notification. Confirm the lock screen shows only the generic prompt, the card appears after opening, and disabling the schedule stops future reminders.
