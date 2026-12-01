Use Elm 0.19.1 with `Platform.worker` programs, one per scenario, and the Elm packages `elm/core` 1.0.5,
`elm/http` 2.0.0, `elm/random` 1.0.0 and `elm/time` 1.0.0. Compile each program to JavaScript with
`elm make --optimize --output=<file>.js <Module>.elm`, and run it from a Node.js 22 entry script that sets
`global.XMLHttpRequest` from the `xhr2` npm package (version 0.2.1), since Node has no XMLHttpRequest for `elm/http`.
No other build tool: install `xhr2` with `npm install` and run the entry script with `node`.
