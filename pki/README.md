# begyn.internal root CA

`begyn-internal-root.crt` is the root of the `begyn.internal` CA (step-ca on
infra-01, see homelab-nix `ops/pki`). A device has to trust it before
`https://<service>.begyn.internal` loads without a certificate warning.

NixOS and nix-darwin hosts get it from `common/begyn-internal-ca.nix`. Phones and
tablets need the manual steps below.

| Field   | Value |
|---------|-------|
| Name    | `begyn.internal Root CA` |
| Expires | 2036-12-02 |
| Scope   | Name-constrained to `begyn.internal` and its subdomains; IP addresses are excluded |
| SHA-256 | `F6:5C:26:A4:11:B8:4C:66:AC:CD:DB:76:C5:6C:CB:42:8A:F3:15:51:2B:D9:02:E9:A7:E7:3D:D1:3B:B6:3E:0E` |

## Before you start

1. Check the file on a computer. The output must match the SHA-256 above:

   ```
   openssl x509 -in pki/begyn-internal-root.crt -noout -fingerprint -sha256
   ```

2. Send `begyn-internal-root.crt` to the device, for example with AirDrop (iOS),
   USB (Android) or as a mail attachment. The certificate is public, so the
   channel does not have to be secret. Never send a private key.

3. Make sure the device can resolve and reach `begyn.internal` hosts. Trusting
   the CA does not provide DNS or network access.

## iOS and iPadOS

Installing and trusting are two separate steps. Both are required.

Install the profile:

1. Open the `.crt` file on the device. If iOS asks, choose the iPhone or iPad as
   the target.
2. Within 8 minutes, open Settings and tap **Profile Downloaded**. After that iOS
   deletes the download and you have to open the file again.
3. Check that the name is `begyn.internal Root CA`, tap **Install** and follow the
   prompts.

Trust it for TLS:

1. Go to **Settings > General > About > Certificate Trust Settings**.
2. Under **Enable full trust for root certificates**, turn on
   `begyn.internal Root CA` and confirm.

If Stolen Device Protection blocks the install, do it from a familiar location, or
turn the protection off and back on again afterwards.

To remove the CA, delete the profile under
**Settings > General > VPN & Device Management**.

## Android

Menu names differ per vendor and version. If a path does not match, search
Settings for "certificate".

1. Save the `.crt` file to the device, for example in Downloads.
2. Go to **Settings > Security & privacy > More security settings >
   Encryption & credentials > Install a certificate**. On Samsung, look under
   **Other security settings** for **Install from device storage** or
   **Install from phone storage**.
3. Choose **CA certificate**, not "Wi-Fi certificate" or
   "VPN & app user certificate".
4. Accept the warning that the CA can monitor traffic. Android shows it for every
   CA; the name constraint limits this one to `begyn.internal`.
5. Select the file. Opening it from a file manager or browser does not work on
   Android 11 and later; the install has to start from Settings.

The CA should now be listed on the **User** tab of **Trusted credentials**, in the
same settings area. Remove it from there as well.

### App support

Android keeps this CA in the user store, which not every app trusts:

| App | Works |
|-----|-------|
| Chrome | Yes. Certificate transparency is only required for public CAs |
| Firefox | After enabling a hidden setting, see below |
| Other apps | Only if the app opts in to user CAs. Apps targeting Android 7 or later do not by default, and there is no device setting to change that |

For Firefox:

1. Go to **Settings > About Firefox** and tap the Firefox logo five times.
2. Go back to **Settings > Secret Settings** and turn on
   **Use third party CA certificates**.
3. Restart Firefox.

## Check that it works

Open a `https://<service>.begyn.internal` page in Safari or Chrome. It should load
without a certificate warning.

| Symptom | Likely cause |
|---------|--------------|
| iOS: still untrusted after install | Full trust is not enabled in Certificate Trust Settings |
| iOS: no Profile Downloaded entry | More than 8 minutes passed, or another profile download replaced it |
| Android: works in Chrome, not in an app | The app does not trust user CAs |
| Host not found or timeout | DNS or network access, not the certificate |
| Warning when browsing to an IP address | Expected, use the `begyn.internal` name |

## Replacing the root

Phones do not follow this repo. When `begyn-internal-root.crt` changes, update the
table above, repeat the steps on every device and remove the old CA.

## References

- [Apple: install a configuration profile](https://support.apple.com/en-us/102400)
- [Apple: trust manually installed certificate profiles](https://support.apple.com/en-us/102390)
- [Google: add and remove certificates on Pixel](https://support.google.com/pixelphone/answer/2844832)
- [Android: network security configuration](https://developer.android.com/privacy-and-security/security-config)
- [Chromium: certificate transparency](https://chromium.googlesource.com/chromium/src/+/main/net/docs/certificate-transparency.md)
- [AdGuard: third-party CAs in Firefox for Android](https://adguard.com/kb/adguard-for-android/solving-problems/firefox-certificates/)
