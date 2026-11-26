# webs port

Vendored from the pin the monorepo builds against:
git+file:///Users/tung/Projects/std23/school-atlas/vendor/webs#HEAD
(webs 0.1~dev, ISC).  Only the core `webs` library (Webs, Webs_url) is
vendored; the monorepo's lib/webs_iomux.ml supplies the evented server
adapter and defines Webs_connector_codec itself.
