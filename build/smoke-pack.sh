#!/usr/bin/env bash
# smoke-pack.sh — the packages as a consumer sees them: a new project that restores them from dist/nupkg (and nothing else of this repository) and runs.
#
#   bash build/smoke-pack.sh <version>      # after `bash build/pack.sh <version>`, which leaves the packages of the layers below in dist/layer-feed
#
# It checks what a unit test cannot: that FSharp.Gui and FSharp.Gui.Charts restore with their dependencies (fsharp-wasm-graphics and fsharp-wasm-core, by the same version), that the dll loads
# and that the sources are in the package where the compiler looks for them (fable/).  The packages cache is the temporary folder's own, so a package of the same version from an
# earlier run cannot be what is tested.
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
VERSION="${1:?usage: smoke-pack.sh <version> [feed of the layers below, for a version that is not released]}"
LAYERS="${2:+<add key=\"layers\" value=\"$(cd "$2" && pwd)\"/>}"
DIR="$(mktemp -d)"; trap 'rm -rf "$DIR"' EXIT
export NUGET_PACKAGES="$DIR/packages"
cd "$DIR"
cat > nuget.config <<XML
<configuration><packageSources><clear/><add key="local" value="$ROOT/dist/nupkg"/>$LAYERS<add key="nuget.org" value="https://api.nuget.org/v3/index.json"/></packageSources></configuration>
XML
cat > Smoke.fsproj <<XML
<Project Sdk="Microsoft.NET.Sdk">
  <PropertyGroup><OutputType>Exe</OutputType><TargetFramework>net10.0</TargetFramework></PropertyGroup>
  <ItemGroup>
    <Compile Include="Program.fs" />
    <PackageReference Include="FSharp.Gui" Version="$VERSION" />
    <PackageReference Include="FSharp.Gui.Charts" Version="$VERSION" />
  </ItemGroup>
</Project>
XML
cat > Program.fs <<'FS'
let theme = FSharp.Gui.Theme.dark
printfn "%s and %s load, the dark theme is %A" (System.Reflection.Assembly.Load("FSharp.Gui").GetName().Name) (System.Reflection.Assembly.Load("FSharp.Gui.Charts").GetName().Name) (theme.GetType().Name)
FS
dotnet run -c Release --nologo -v q
for id in FSharp.Gui FSharp.Gui.Charts; do
  lower="$(echo "$id" | tr '[:upper:]' '[:lower:]')"
  ls "$NUGET_PACKAGES/$lower/$VERSION/fable/"*.fsproj > /dev/null || { echo "$id: no sources under fable/" >&2; exit 1; }
done
echo "smoke: the packages restore, load and carry their sources"
