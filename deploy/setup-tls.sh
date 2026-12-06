#!/bin/bash
# One-time TLS setup for a domain family on the deploy host (evo-x2):
# a certbot lineage for the apex and its wildcard, DNS-01 through
# Route 53, installed for HAProxy.
#
# - Creates an access key for the certbot-evo-x2 IAM user (least
#   privilege: DNS-01 record changes in the data-ui.com hosted zone)
# - Installs it as root's AWS credentials (certbot renewals run as root)
# - Installs the HAProxy renewal hook
# - Obtains the certificate via certbot (DNS-01 through Route 53)
# - Builds the combined pem and adds /etc/haproxy/certs/ to the :443
#   bind, so SNI picks the right cert per domain from here on
#
# TLS_DOMAIN names the lineage (default demo.data-ui.com); the
# certificate covers it and *.<TLS_DOMAIN>. The IAM user needs a
# policy scoped to that domain's hosted zone first (docs/deployment.md,
# TLS), which this script does not create.
#
# TLS_RETIRE_CRT is the path of an explicit cert on the :443 bind that
# the new lineage replaces, a paid certificate say. It is dropped from
# the bind once the lineage's pem is in place; the file stays on disk.
#
# Run as your normal user; sudo is used where needed. Renewals are
# automatic afterwards via certbot.timer + the deploy hook.
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
LINEAGE="${TLS_DOMAIN:-demo.data-ui.com}"
CERTS_DIR="/etc/haproxy/certs"
HOOK_SRC="$SCRIPT_DIR/letsencrypt-haproxy-hook.sh"
HOOK_DST="/etc/letsencrypt/renewal-hooks/deploy/haproxy-pem.sh"
HAPROXY_CFG="/etc/haproxy/haproxy.cfg"
IAM_USER="certbot-evo-x2"
RETIRE_CRT="${TLS_RETIRE_CRT:-}"

# The path becomes a sed pattern, so allow nothing regex-special
# beyond the dot, which is escaped.
if [[ -n "$RETIRE_CRT" && ! "$RETIRE_CRT" =~ ^/[A-Za-z0-9._/-]+$ ]]; then
    echo "TLS_RETIRE_CRT must be an absolute path of [A-Za-z0-9._/-]," >&2
    echo "got: $RETIRE_CRT" >&2
    exit 1
fi
RETIRE_CRT_RE="${RETIRE_CRT//./\\.}"

# 1. Root AWS credentials for certbot-dns-route53. TLS_AWS_AUTH=
# instance-role (prod-2) skips this step entirely — no IAM call, no
# credentials file; certbot's Route 53 plugin then authenticates with
# the instance role (whose policy allows changing only the ACME TXT
# record). Without the variable the script behaves byte-identically
# on evo-x2.
if [[ "${TLS_AWS_AUTH:-}" == "instance-role" ]]; then
    echo "TLS_AWS_AUTH=instance-role: certbot uses the instance role; skipping IAM and credentials."
elif sudo test -f /root/.aws/credentials; then
    echo "Root AWS credentials already present; leaving them alone."
else
    key=$(aws iam create-access-key --user-name "$IAM_USER" \
              --query 'AccessKey.[AccessKeyId,SecretAccessKey]' \
              --output text)
    sudo mkdir -p /root/.aws
    printf '[default]\naws_access_key_id = %s\naws_secret_access_key = %s\n' \
           $key | sudo tee /root/.aws/credentials >/dev/null
    sudo chmod 700 /root/.aws
    sudo chmod 600 /root/.aws/credentials
    printf '[default]\nregion = us-east-1\n' \
        | sudo tee /root/.aws/config >/dev/null
    echo "Installed root AWS credentials (key id ${key%%	*})."
fi

# 2. Renewal hook (before certonly, so first issuance triggers it too).
sudo install -D -m 755 "$HOOK_SRC" "$HOOK_DST"
echo "Installed renewal hook at $HOOK_DST."

# 2b. ACME account: a fresh host has none, and `certbot certonly -n`
# refuses to agree to the ToS on first use. CERTBOT_EMAIL when set,
# else --register-unsafely-without-email (the lineage lives on /data,
# so this runs at most once per fresh-lane launch; the Let's Encrypt
# five-per-week limit for the shared name set is the reason the adopt
# lane reuses the on-volume lineage instead).
if ! sudo test -d /etc/letsencrypt/accounts; then
    echo "No ACME account; registering one..."
    if [[ -n "${CERTBOT_EMAIL:-}" ]]; then
        sudo certbot register -n --agree-tos -m "$CERTBOT_EMAIL"
    else
        sudo certbot register -n --agree-tos --register-unsafely-without-email
    fi
fi

# 3. Certificate. The wildcard does not cover the bare domain, so
# request both. Idempotent: certbot keeps the existing lineage if it is
# still valid.
sudo certbot certonly --dns-route53 -n \
     --cert-name "$LINEAGE" \
     -d "$LINEAGE" -d "*.$LINEAGE"

# 4. Make sure the combined pem exists (the deploy hook only fires on
# new issuance, not when certbot decides the cert is still valid).
if sudo test ! -f "$CERTS_DIR/$LINEAGE.pem"; then
    sudo RENEWED_LINEAGE="/etc/letsencrypt/live/$LINEAGE" "$HOOK_DST"
fi

# 5. Add the certs directory to the :443 bind. The existing explicit
# cert stays first, so it remains the default for non-SNI clients.
if ! grep -Eq "bind \*:443 .*crt $CERTS_DIR/" "$HAPROXY_CFG"; then
    sudo sed -i \
         "s|^\( *bind \*:443 ssl crt [^ ]*\)$|\1 crt $CERTS_DIR/|" \
         "$HAPROXY_CFG"
    echo "Added crt $CERTS_DIR/ to the :443 bind in $HAPROXY_CFG."
fi

# 5b. Retire the explicit cert (TLS_RETIRE_CRT). An explicit crt wins
# over a directory pem carrying the same names, so every reload up to
# here kept serving the old certificate; this edit is the switch. Only
# once the replacement pem is on disk and the certs directory is on
# the bind, so the bind never loses a certificate.
if [[ -n "$RETIRE_CRT" ]]; then
    if ! { sudo test -s "$CERTS_DIR/$LINEAGE.pem" \
           && grep -Eq "bind \*:443 .*crt $CERTS_DIR/" "$HAPROXY_CFG"; }; then
        echo "Not retiring $RETIRE_CRT: no $CERTS_DIR/$LINEAGE.pem," \
             "or the certs directory is not on the :443 bind." >&2
        exit 1
    fi
    # First cert on the line, or after another crt. The sed keeps the
    # separator it matched, so the neighbouring tokens stay apart.
    if grep -Eq \
         "^ *bind \*:443 ssl( crt|.* crt) $RETIRE_CRT_RE( |\$)" "$HAPROXY_CFG"
    then
        sudo sed -E -i \
             "/^ *bind \*:443 ssl /s@( crt $RETIRE_CRT_RE)( |\$)@\2@" \
             "$HAPROXY_CFG"
        echo "Removed crt $RETIRE_CRT from the :443 bind in $HAPROXY_CFG."
    else
        echo "crt $RETIRE_CRT is not on the :443 bind; nothing to retire."
    fi
fi

# 6. Validate and reload.
if [[ -d /etc/haproxy/conf.d ]]; then
    sudo haproxy -c -f "$HAPROXY_CFG" -f /etc/haproxy/conf.d >/dev/null
else
    sudo haproxy -c -f "$HAPROXY_CFG" >/dev/null
fi
sudo systemctl reload haproxy
echo
echo "Done. Verify with:"
if getent hosts "anything.$LINEAGE" >/dev/null; then
    echo "  curl -sv https://anything.$LINEAGE 2>&1 | grep -E 'subject|issuer'"
else
    # No wildcard DNS record for this family: ask HAProxy directly.
    echo "  openssl s_client -connect 127.0.0.1:443" \
         "-servername anything.$LINEAGE </dev/null 2>/dev/null" \
         "| openssl x509 -noout -issuer -enddate"
fi
if [[ -n "$RETIRE_CRT" ]]; then
    echo "To roll back, put 'crt $RETIRE_CRT' back on the :443 bind" \
         "and reload."
fi
