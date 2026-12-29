#!/usr/bin/env python3
#
# OAuth2 tokens for mbsync, msmtp and neomutt.
#
#   mutt_oauth2.py --login               check every account; log in where needed
#   mutt_oauth2.py --login ADDRESS...    log in to these accounts again
#   mutt_oauth2.py TOKENFILE             print an access token
#
# Each account has a file in ~/.local/state/xoauth2-tokens, named after its address with
# a "." for the "@". It isn't encrypted, and whoever has it can read the mail. It also
# holds the client ID and secret: to change those, delete it, then use --login.
#
# Rewritten from the Mutt OAuth2 token management script, version 2020-08-07
#   Copyright (C) 2020 Alexander Perlis
#
#   This program is free software; you can redistribute it and/or
#   modify it under the terms of the GNU General Public License as
#   published by the Free Software Foundation; either version 2 of the
#   License, or (at your option) any later version.
#
#   This program is distributed in the hope that it will be useful,
#   but WITHOUT ANY WARRANTY; without even the implied warranty of
#   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
#   General Public License for more details.
#
#   You should have received a copy of the GNU General Public License
#   along with this program; if not, write to the Free Software
#   Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA
#   02110-1301, USA.
'''OAuth2 tokens for mbsync, msmtp and neomutt'''

import argparse
import base64
import contextlib
import fcntl
import hashlib
import http.server
import imaplib
import json
import os
import readline  # pylint: disable=unused-import  # input() can then take long lines
import secrets
import sys
import time
import urllib.error
import urllib.parse
import urllib.request
import webbrowser
from datetime import datetime, timedelta, timezone
from pathlib import Path

ACCOUNTS = {
    'kavanagh.ryan@uqam.ca': 'microsoft',
    '9rak@queensu.ca': 'microsoft',
    'rkavanag@alumni.cmu.edu': 'google',
    'ryanakca@gmail.com': 'google',
    'ryan.a.kavanagh@gmail.com': 'google',
}

PROVIDERS = {
    'google': {
        'authorize': 'https://accounts.google.com/o/oauth2/auth',
        'token': 'https://oauth2.googleapis.com/token',
        'imap': 'imap.gmail.com',
        'scope': 'https://mail.google.com/',
    },
    'microsoft': {
        'authorize': 'https://login.microsoftonline.com/common/oauth2/v2.0/authorize',
        'device': 'https://login.microsoftonline.com/common/oauth2/v2.0/devicecode',
        'token': 'https://login.microsoftonline.com/common/oauth2/v2.0/token',
        'redirect': 'https://login.microsoftonline.com/common/oauth2/nativeclient',
        'imap': 'outlook.office365.com',
        'scope': ('offline_access https://outlook.office.com/IMAP.AccessAsUser.All '
                  'https://outlook.office.com/POP.AccessAsUser.All '
                  'https://outlook.office.com/SMTP.Send'),
    },
}

STATE = Path(os.environ.get('XDG_STATE_HOME') or Path.home() / '.local/state')
TOKENS = STATE / 'xoauth2-tokens'
TIMEOUT = 30


class Failed(Exception):
    '''Something went wrong; logging in again wouldn't help.'''


class LoginNeeded(Failed):
    '''Only the user can get a new token.'''


def token_file(address):
    '''The token file of an account.'''
    return TOKENS / address.replace('@', '.')


def read(path):
    '''Read a token file.'''
    try:
        token = json.loads(path.read_bytes())
        if not isinstance(token, dict):
            raise ValueError
    except FileNotFoundError:
        raise LoginNeeded('no token file') from None
    except ValueError:
        raise LoginNeeded('token file is empty or damaged') from None
    except OSError as err:
        raise Failed(err) from None
    if token.get('registration') not in PROVIDERS or not token.get('client_id'):
        raise LoginNeeded('token file is incomplete')
    return token


def write(path, token):
    '''Replace a token file in one step: readers see the old one or the new one.'''
    new = path.with_name(f'.{path.name}.new')
    new.unlink(missing_ok=True)
    with open(new, 'x', encoding='utf-8',
              opener=lambda name, flags: os.open(name, flags, 0o600)) as file:
        json.dump(token, file)
        file.flush()
        os.fsync(file.fileno())
    new.replace(path)


@contextlib.contextmanager
def lock(directory):
    '''Let one program at a time change the token files.'''
    handle = os.open(directory, os.O_RDONLY)
    try:
        fcntl.flock(handle, fcntl.LOCK_EX)
        yield
    finally:
        os.close(handle)


def post(url, **fields):
    '''Send a form, and return the JSON answer: OAuth2 errors are answers too.'''
    try:
        with urllib.request.urlopen(url, urllib.parse.urlencode(fields).encode(),
                                    timeout=TIMEOUT) as answer:
            return json.load(answer)
    except urllib.error.HTTPError as err:
        try:
            answer = json.load(err)
            if 'error' in answer:
                return answer
        except (ValueError, TypeError, OSError):
            pass
        raise Failed(f'{urllib.parse.urlsplit(url).netloc}: {err}') from None
    except (OSError, ValueError) as err:
        raise Failed(f'{urllib.parse.urlsplit(url).netloc}: {err}') from None


def store_answer(token, answer):
    '''Add the tokens of an answer to an account's.'''
    if 'error' in answer:
        text = f"{answer['error']}: {answer.get('error_description', '')}".splitlines()[0]
        if answer['error'] in ('invalid_grant', 'interaction_required', 'login_required',
                               'consent_required'):
            raise LoginNeeded(text)
        raise Failed(text)
    expires = datetime.now(timezone.utc) + timedelta(seconds=int(answer['expires_in']))
    token.update(access_token=answer['access_token'],
                 access_token_expiration=expires.isoformat(),
                 # Without a new one, the old one stays valid
                 refresh_token=answer.get('refresh_token') or token.get('refresh_token', ''))


def is_fresh(token):
    '''Whether the access token is good for another five minutes.'''
    # Files from the old script have local times: astimezone() accepts both
    expires = token.get('access_token_expiration')
    return bool(token.get('access_token') and expires
                and datetime.fromisoformat(expires).astimezone()
                > datetime.now(timezone.utc) + timedelta(minutes=5))


def access_token(path, renew=False):
    '''Return an account's access token, with a new one if it is old, or on request.'''
    token = read(path)
    if is_fresh(token) and not renew:
        return token['access_token']
    with lock(path.parent):
        token = read(path)      # another program may just have renewed it
        if renew or not is_fresh(token):
            if not token.get('refresh_token'):
                raise LoginNeeded('never logged in')
            store_answer(token, post(PROVIDERS[token['registration']]['token'],
                                     client_id=token['client_id'],
                                     client_secret=token.get('client_secret', ''),
                                     refresh_token=token['refresh_token'],
                                     grant_type='refresh_token'))
            write(path, token)
    return token['access_token']


class Redirect(http.server.BaseHTTPRequestHandler):
    '''Receives the answer from the browser, on this machine.'''
    def do_GET(self):  # pylint: disable=invalid-name
        '''Keep the answer; ignore the rest, such as favicon.ico.'''
        query = dict(urllib.parse.parse_qsl(urllib.parse.urlsplit(self.path).query))
        if query.get('state') != self.server.state or not {'code', 'error'} & set(query):
            self.send_error(404)
            return
        self.server.answer = query
        self.send_response(200)
        self.send_header('Content-Type', 'text/plain')
        self.end_headers()
        self.wfile.write(b'You can close this tab, and go back to the terminal.\n')
        self.server.shutdown()

    def log_message(self, *_):  # pylint: disable=arguments-differ
        '''Print nothing: the address has the code.'''


def browser_login(provider, token):
    '''Log in with a browser on this machine.'''
    verifier = secrets.token_urlsafe(64)
    digest = hashlib.sha256(verifier.encode()).digest()
    state = secrets.token_urlsafe(16)
    # Threads, because browsers may also open connections that they don't use
    with http.server.ThreadingHTTPServer(('127.0.0.1', 0), Redirect) as server:
        server.state, server.answer = state, None
        local = token['authflow'] == 'localhostauthcode'
        redirect = f'http://localhost:{server.server_port}/' if local else provider['redirect']
        url = provider['authorize'] + '?' + urllib.parse.urlencode({
            'client_id': token['client_id'],
            'scope': provider['scope'],
            'login_hint': token['email'],
            'response_type': 'code',
            'redirect_uri': redirect,
            'state': state,
            'code_challenge': base64.urlsafe_b64encode(digest).decode().rstrip('='),
            'code_challenge_method': 'S256',
        }, quote_via=urllib.parse.quote)
        print(f"  Log in as {token['email']}. If no browser opens, open this address "
              f'on this machine:\n  {url}', flush=True)
        webbrowser.open(url)
        if local:
            server.serve_forever()
            answer = server.answer
        else:
            text = input('  Then paste the address of the page where you end up: ').strip()
            answer = dict(urllib.parse.parse_qsl(urllib.parse.urlsplit(text).query))
            if not answer:
                answer = {'code': text}
    if 'code' not in answer or not answer['code']:
        raise Failed(f"login refused: {answer.get('error_description') or answer.get('error')}")
    return post(provider['token'],
                client_id=token['client_id'], client_secret=token.get('client_secret', ''),
                scope=provider['scope'], redirect_uri=redirect, code=answer['code'],
                code_verifier=verifier, grant_type='authorization_code')


def device_login(provider, token):
    '''Log in with a short code, in any browser.'''
    device = post(provider['device'], client_id=token['client_id'], scope=provider['scope'])
    if 'error' in device:
        return device
    print(f"  Log in as {token['email']}. {device['message']}", flush=True)
    wait = int(device.get('interval', 5))
    while True:
        time.sleep(wait)
        answer = post(provider['token'], client_id=token['client_id'],
                      client_secret=token.get('client_secret', ''),
                      device_code=device['device_code'],
                      grant_type='urn:ietf:params:oauth:grant-type:device_code')
        if answer.get('error') == 'slow_down':
            wait += 5
        elif answer.get('error') != 'authorization_pending':
            return answer


def check_imap(provider, token):
    '''Log in to the IMAP server: fails if the user chose the wrong account.'''
    sasl = f"user={token['email']}\1auth=Bearer {token['access_token']}\1\1"
    replies = iter([sasl.encode()])
    try:
        with imaplib.IMAP4_SSL(provider['imap'], timeout=TIMEOUT) as imap:
            # After an error, the server wants an empty reply
            imap.authenticate('XOAUTH2', lambda _: next(replies, b''))
            # Microsoft only notices the wrong account at the next command
            imap.list()
    except (imaplib.IMAP4.abort, OSError) as err:
        raise Failed(f"{provider['imap']}: {err}") from None
    except imaplib.IMAP4.error as err:
        raise Failed(f"got a token, but {provider['imap']} doesn't accept it for "
                     f"{token['email']}. Did you choose another account in the browser? "
                     f'({err})') from None


def new_token(address, provider):
    '''The settings of an account without a usable token file.'''
    token = {'registration': provider, 'email': address}
    if provider == 'google':
        # All Google accounts use the same client
        for other, its_provider in ACCOUNTS.items():
            with contextlib.suppress(Failed):
                if its_provider == provider:
                    known = read(token_file(other))
                    return token | {'authflow': 'localhostauthcode',
                                    'client_id': known['client_id'],
                                    'client_secret': known.get('client_secret', '')}
        token['authflow'] = 'localhostauthcode'
    print(f'  No client ID for {address} on this machine yet.')
    token['client_id'] = input('  Client ID: ').strip()
    token['client_secret'] = input('  Client secret (may be empty): ').strip()
    while token.get('authflow') not in ('authcode', 'localhostauthcode', 'devicecode'):
        token['authflow'] = input('  Login (authcode, localhostauthcode or devicecode): ').strip()
    return token


def login(address):
    '''Log in to an account, and keep its token if it works.'''
    path = token_file(address)
    try:
        token = read(path)
    except LoginNeeded:
        token = new_token(address, ACCOUNTS[address])
    if token['registration'] == 'google':
        token['authflow'] = 'localhostauthcode'     # Google has stopped the others
    provider = PROVIDERS[token['registration']]
    start = device_login if token.get('authflow') == 'devicecode' else browser_login
    answer = start(provider, token)
    token['refresh_token'] = ''
    store_answer(token, answer)
    if not token['refresh_token']:
        raise Failed('the server gave no refresh token')
    check_imap(provider, token)
    with lock(TOKENS):
        write(path, token)


def login_all(addresses):
    '''Log in to these accounts, or to all that need it. Returns the exit status.'''
    unknown = set(addresses) - set(ACCOUNTS)
    if unknown:
        sys.exit(f"Unknown: {', '.join(sorted(unknown))}. "
                 f"Known: {', '.join(ACCOUNTS)}")
    TOKENS.mkdir(mode=0o700, parents=True, exist_ok=True)
    status = 0
    for address in addresses or ACCOUNTS:
        try:
            if not addresses:
                try:
                    access_token(token_file(address), renew=True)
                    print(f'{address}: ok')
                    continue
                except LoginNeeded as err:
                    print(f'{address}: {err}')
            login(address)
            print(f'{address}: logged in')
        except Failed as err:
            print(f'{address}: FAILED: {err}')
            status = 1
    return status


def main():
    '''Read the command line.'''
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--login', action='store_true',
                        help='log in to these accounts, or to all that need it')
    parser.add_argument('names', nargs='*', metavar='TOKENFILE | ADDRESS')
    # From the old script, still in the configuration of mbsync, msmtp and neomutt
    for option in '--encryption-pipe', '--decryption-pipe':
        parser.add_argument(option, choices=['cat'], help=argparse.SUPPRESS)
    for option in '--client-id', '--client-secret':
        parser.add_argument(option, help=argparse.SUPPRESS)
    args = parser.parse_args()
    if args.login:
        sys.exit(login_all(args.names))
    if len(args.names) != 1:
        parser.error('one TOKENFILE, or --login')
    # Only a token may go to standard output: it is taken for the password
    try:
        print(access_token(Path(args.names[0])))
    except LoginNeeded as err:
        sys.exit(f'{args.names[0]}: {err}. Run: mutt_oauth2.py --login')
    except Failed as err:
        sys.exit(f'{args.names[0]}: {err}')


if __name__ == '__main__':
    try:
        main()
    except (KeyboardInterrupt, EOFError):
        sys.exit('\nStopped.')
