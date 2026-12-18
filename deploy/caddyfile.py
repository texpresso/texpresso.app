#!/usr/bin/env python3
"""A Caddyfile serving a deployment made with HOST=files (deploy.sh):
the app's host (and the site's, on a host of its own) as Cloudflare
serves them, from their _headers and _redirects, and the data host as
deploy/BUNDLES.md says.

Usage: caddyfile.py [--data ORIGIN ROOT ENCODING] [--host ORIGIN ROOT ASSETS]...

  --data   the data host: its origin (DATA_URL), the directory it serves,
           and br when every file there is stored compressed (served with
           Content-Encoding: br), none when as is
  --host   a host of the app or the site: its origin, the directory it
           serves, and the directory deploy.sh built it in, whose _headers
           and _redirects it follows

Writes the Caddyfile on stdout. Of _headers (Cloudflare's format): a
rule is a path pattern (`*` for any characters) and `Name: value` lines,
`! Name` removing a header set before; the rules apply in their order.
Of _redirects: `FROM TO [CODE]`, FROM with a final `*` whose match TO
gives as `:splat`.
"""

import os, sys


def quote(s):
    return '"' + s.replace('\\', '\\\\').replace('"', '\\"') + '"'


def matcher(name, pattern):
    """A Caddy named matcher for a path pattern of _headers or _redirects"""
    return f'@{name} path {pattern}'


def read_headers(path):
    """[(pattern, [(name, value or None)])]"""
    rules = []
    if not os.path.exists(path):
        return rules
    for line in open(path, encoding='utf-8'):
        line = line.rstrip('\n')
        if not line.strip() or line.lstrip().startswith('#'):
            continue
        if not line[0].isspace():
            rules.append((line.strip(), []))
        elif line.strip().startswith('!'):
            rules[-1][1].append((line.strip()[1:].strip(), None))
        else:
            name, value = line.strip().split(':', 1)
            rules[-1][1].append((name.strip(), value.strip()))
    return rules


def read_redirects(path):
    """[(from, to, code)]"""
    result = []
    if not os.path.exists(path):
        return result
    for line in open(path, encoding='utf-8'):
        parts = line.split()
        if not parts or parts[0].startswith('#'):
            continue
        result.append((parts[0], parts[1], parts[2] if len(parts) > 2 else '301'))
    return result


def host_block(origin, root, assets):
    out = [f'{origin} {{', f'\troot * {root}']
    for i, (src, to, code) in enumerate(read_redirects(os.path.join(assets, '_redirects'))):
        if src.endswith('*'):
            prefix = src[:-1]
            out.append(f'\t@r{i} path_regexp r{i} ^{prefix.replace(".", "[.]")}(.*)$')
            out.append(f'\tredir @r{i} {to.replace(":splat", "{re.r" + str(i) + ".1}")} {code}')
        else:
            out.append(f'\t@r{i} path {src}')
            out.append(f'\tredir @r{i} {to} {code}')
    for i, (pattern, headers) in enumerate(read_headers(os.path.join(assets, '_headers'))):
        out.append('\t' + matcher(f'h{i}', pattern))
        for name, value in headers:
            out.append(f'\theader @h{i} ' + (f'-{name}' if value is None else f'{name} {quote(value)}'))
    out += [
        '\t# The deployment files are not served',
        '\t@hidden path /_headers /_redirects',
        '\trespond @hidden 404',
        '\t# Pages without .html, as Cloudflare serves them',
        '\ttry_files {path} {path}.html',
        '\tencode zstd gzip',
        '\tfile_server',
        '}',
    ]
    return out


def data_block(origin, root, encoding):
    out = [
        f'{origin} {{',
        f'\troot * {root}',
        '\t# Read by any origin: the app, its other deployments, the VS Code',
        '\t# extension\'s webviews',
        '\theader Access-Control-Allow-Origin *',
        '\theader Cache-Control "public, max-age=31536000, immutable"',
    ]
    if encoding == 'br':
        out += [
            '\t# Every file is stored compressed: served as it is, never',
            '\t# compressed again (no encode here)',
            '\theader Content-Encoding br',
        ]
    out += ['\tfile_server', '}']
    return out


def main(args):
    blocks = []
    while args:
        if args[0] == '--data' and len(args) >= 4:
            blocks.append(data_block(*args[1:4])); args = args[4:]
        elif args[0] == '--host' and len(args) >= 4:
            blocks.append(host_block(*args[1:4])); args = args[4:]
        else:
            sys.exit(__doc__)
    print('# Made by deploy/caddyfile.py (deploy.sh, HOST=files)\n')
    print('\n\n'.join('\n'.join(b) for b in blocks))


if __name__ == '__main__':
    main(sys.argv[1:])
