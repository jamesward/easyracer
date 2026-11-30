// Runs one scenario: node run.js <scenario number> <base url>
// Loads the compiled Elm worker app/EasyRacer/Scenario<n>.js, prints its result, and exits.
global.XMLHttpRequest = require('xhr2');

const [scenarioNum, baseUrl] = process.argv.slice(2);
if (!/^\d+$/.test(scenarioNum || '') || !baseUrl) {
  console.error('Usage: node run.js <scenario number> <base url>');
  process.exit(2);
}

const name = 'Scenario' + scenarioNum;
const { Elm } = require('./app/EasyRacer/' + name);
const scenario = Elm.EasyRacer[name].init({
  flags: baseUrl.replace(/\/+$/, '')
});

// For scenario 10
if (typeof scenario.ports.sendCpuUsageRequest !== 'undefined') {
  scenario.ports.sendCpuUsageRequest.subscribe(function (wallTime) {
    const cpuUsage = process.cpuUsage();
    scenario.ports.receiveCpuUsageResponse.send({
      'wall': wallTime,
      'user': cpuUsage.user,
      'system': cpuUsage.system
    });
  });
}
if (typeof scenario.ports.sendFetchRequest !== 'undefined') {
  scenario.ports.sendFetchRequest.subscribe(function (url) {
    fetch(url, { 'redirect': 'manual' }).then(response => {
      response.text().then(text => {
        scenario.ports.receiveFetchResponse.send({
          'statusCode': response.status,
          'bodyText': text
        });
      });
    });
  });
}

scenario.ports.sendResult_.subscribe(function (scenarioResult) {
  // exit even if requests or timers are still pending
  if (scenarioResult.isError) {
    process.stderr.write('Scenario ' + scenarioNum + ' failed: ' + scenarioResult.value + '\n', () => process.exit(1));
  } else {
    process.stdout.write(scenarioResult.value + '\n', () => process.exit(0));
  }
});
