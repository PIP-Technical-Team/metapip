"""Add build dates from the public Pages sites to the pkgdown homepage."""

from concurrent.futures import ThreadPoolExecutor
from datetime import datetime, timezone
from pathlib import Path
import re
from urllib.error import HTTPError
from urllib.request import Request, urlopen


PAGES = "https://pip-technical-team.github.io"
SITES = (
    "metapip", "pipaux", "pipdata", "pipload", "wbpip",
    "pipster", "pipapi", "pipfun", "pipsystem", "pipfaker"
)
HOME = Path("pkgdown/index.md")
PLACEHOLDER = "<!-- PIP_DOCS_CATALOG -->"
UTC_MINUTE = "%Y-%m-%dT%H:%MZ"


def published_build_date(name):
    if name == "metapip":
        return datetime.now(timezone.utc)

    metadata = "build-date.txt" if name == "pipsystem" else "pkgdown.yml"
    url = f"{PAGES}/{name}/{metadata}"
    request = Request(url, headers={"Cache-Control": "no-cache"})
    try:
        with urlopen(request, timeout=15) as response:
            body = response.read().decode("utf-8")
    except HTTPError as error:
        if error.code == 404:
            print(f"No published build date for {name}: {url}", flush=True)
            return None
        raise

    if metadata == "pkgdown.yml":
        match = re.search(r"^last_built: ['\"]?([0-9TZ:-]+)['\"]?\s*$", body, re.M)
        if not match:
            raise ValueError(f"Missing last_built in {url}")
        body = match.group(1)

    return datetime.strptime(body.strip(), UTC_MINUTE).replace(tzinfo=timezone.utc)


def render_catalog(dates):
    rows = ["| Site | Docs built (UTC) |", "| --- | --- |"]
    for name, date in zip(SITES, dates):
        label = "pipfaker (in progress)" if name == "pipfaker" else name
        stamp = date.strftime("%Y-%m-%d %H:%M") if date else "Unavailable"
        rows.append(f"| [{label}]({PAGES}/{name}/) | {stamp} |")
    return "\n".join(rows)


def main():
    source = HOME.read_text()
    if source.count(PLACEHOLDER) != 1:
        raise ValueError(f"Expected one catalog placeholder in {HOME}")
    with ThreadPoolExecutor() as executor:
        catalog = render_catalog(executor.map(published_build_date, SITES))
    HOME.write_text(source.replace(PLACEHOLDER, catalog))


if __name__ == "__main__":
    main()
