# The default site

What `deploy/deploy.sh` serves around the app when the configuration sets
no `SITE_DIR`: a page leading to the app. A site of your own has the same
layout (see the comments at the top of `deploy.sh`):

- `public/`: static files at the root of the site's host, with
  `_headers` and `_redirects`;
- `functions/`: Pages Functions, `functions/A/B.js` answering `/A/B`;
- `schema.sql`: the tables of the D1 database they use.

Links to the app are written for `SITE_APP_LINK` (here
`https://app.example.com`, the default), which the deployment replaces with
`APP_URL`. The `frame-src` of `_headers` lets the page of the app's former
address (`MOVED_FROM`, `deploy/moved.html`) show the app in a frame.
