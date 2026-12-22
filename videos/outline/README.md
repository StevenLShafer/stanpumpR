# The curriculum outline, as a Word document

`build-outline.cjs` writes `videos/out/stanpumpR-video-curriculum.docx`: the
plan in `docs/video-series.md` set out for circulation and comment, plus the
section on what the plan still leaves out.

```
npm install docx            # not a dependency of the repository; install it anywhere
NODE_PATH=<where>/node_modules node videos/outline/build-outline.cjs videos/out/stanpumpR-video-curriculum.docx
```

`docx` is deliberately **not** added to `videos/build/package.json`: nothing in
the episode pipeline needs it, and a document written once for comment should
not put a dependency in the way of a build that makes films.

**`docs/video-series.md` is the source of record**, not this script. When the
curriculum changes there, change it here too and rebuild; the two are kept in
step by hand, which is tolerable for a document rebuilt a few times a year and
would not be for anything the films are made from.

The output is gitignored with the rest of `videos/out/`. Word documents are
binaries that do not diff, and this one is meant to be read and commented on
elsewhere rather than reviewed in a pull request.
