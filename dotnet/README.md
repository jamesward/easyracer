C# on .NET 8
------------

C# implementation that uses only the .NET 8 base class library: `Task`s and `CancellationToken`s for concurrency, and
`HttpClient` for HTTP. All the scenarios are in `EasyRacer/Program.cs`.

Build:
```
dotnet publish EasyRacer -c Release -o out
```

Run all scenarios against a manually started scenario server on `localhost:8080`:
```
dotnet out/EasyRacer.dll
```

Run one scenario:
```
dotnet out/EasyRacer.dll 4 http://localhost:8080
```

Verify all scenarios against a scenario server started with a random seed:
```
../.github/scripts/verify.sh dotnet out/EasyRacer.dll
```
