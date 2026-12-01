Use F# on .NET 9 with Rx.NET through `FSharp.Control.Reactive` 6.1.2 (NuGet, which brings in `System.Reactive`) for
concurrency, plus `FSharpx.Async` 1.14.1 (NuGet), and the BCL's `System.Net.Http.HttpClient` for HTTP. Avoid project
overhead: write the client as a single F# script that references the packages with `#r "nuget: FSharp.Control.Reactive, 6.1.2"`
and `#r "nuget: FSharpx.Async, 1.14.1"`, and run it with `dotnet fsi`.
