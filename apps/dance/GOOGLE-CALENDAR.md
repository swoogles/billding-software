# Subscribe with Google

The Dance app uses three public Google calendars for Uprising, Roller Disco and both together. Each calendar includes all shared dates once. Subscriptions stay with the originally chosen schedule when a dancer changes the Pieces filter.

## One-time setup

1. In the [Google Cloud project](https://console.cloud.google.com/apis/library/calendar-json.googleapis.com?project=937486186657) for Billding Software, enable the Google Calendar API.
2. In [Google Auth Platform → Clients](https://console.cloud.google.com/auth/clients?project=937486186657), edit the web client used by `AUTH_GOOGLE_CLIENT_ID`. Keep the sign-in redirect and add this exact [authorized redirect](https://developers.google.com/identity/protocols/oauth2/web-server) for Dance.

   `https://dance.billdingsoftware.com/api/calendar/google/callback`

3. In [Data Access](https://console.cloud.google.com/auth/scopes?project=937486186657), declare the three scopes below. Check the audience and [Google verification requirements](https://developers.google.com/identity/protocols/oauth2/production-readiness/sensitive-scope-verification) before inviting dancers. In testing, allow the organizer and test accounts.
4. Sign in to Dance as a Billding administrator. Open [Calendar setup](https://dance.billdingsoftware.com/api/calendar/google/setup), choose **Connect organizer** and select the account that will own the calendars. This creates three secondary calendars and populates them. Use the same account for reconnection.
5. Choose **Publish Dance calendars** with that account. This grants public read access to those calendars. The app asks separately for sharing access and keeps no sharing token. Only public schedule information belongs on these calendars. Keep private notes and guest lists elsewhere.
6. Confirm setup reports three calendars published. On a phone, choose **Schedule → Subscribe to my schedule → Subscribe with Google** and verify the selected calendar appears once. Changing pieces requires subscribing to the new combination and removing the previous subscription in Google Calendar.

## Access and maintenance

Google's [calendar scopes](https://developers.google.com/workspace/calendar/api/auth) are requested separately.

| Action | Scope | Retention |
| --- | --- | --- |
| Subscribe | `https://www.googleapis.com/auth/calendar.calendarlist` | One request to check, add or show the chosen calendar. No dancer tokens stored. |
| Connect organizer | `https://www.googleapis.com/auth/calendar.app.created` | The encrypted publisher refresh token lets Dance keep its own calendars up to date. |
| Publish | `https://www.googleapis.com/auth/calendar.acls` | One setup step to publish the three calendars. |

Dance uses the existing Google web client and a separate callback. Ordinary sign-in requests the same permissions as before. The publisher encrypts its refresh token using a key derived from `AUTH_SIGNING_KEY`. Reconnect the organizer if the key rotates or Google revokes access.

The server syncs on startup and hourly. It updates only events tagged by Dance. Keep event IDs stable when moving dates. A sync error logs a Google status code without credentials or response content. The public [status endpoint](https://dance.billdingsoftware.com/api/calendar/google) lists the available schedule filenames. An empty list keeps the original Apple Calendar and copy-link options available.

Run `sbt danceClient/testFull danceServer/testFull danceSharedJVM/testFull danceSharedJS/testFull platformAuth/testFull` to exercise the integration with a simulated Google API and the local test database.
