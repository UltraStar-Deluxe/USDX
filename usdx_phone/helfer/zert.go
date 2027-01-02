package main

import (
	"crypto/ecdsa"
	"crypto/elliptic"
	"crypto/rand"
	"crypto/tls"
	"crypto/x509"
	"crypto/x509/pkix"
	"encoding/pem"
	"math/big"
	"net"
	"os"
	"path/filepath"
	"slices"
	"time"
)

// zertifikat lädt das selbst ausgestellte Zertifikat oder erzeugt ein neues. Es bleibt so lange
// gleich wie möglich: Bei einem neuen Zertifikat fragt jedes Telefon wieder nach.
// Neu ausgestellt wird nur bei Ablauf oder wenn der PC eine bisher unbekannte Adresse bekommt.
func zertifikat(ordner string, ips []net.IP) (tls.Certificate, error) {
	zd, kd := filepath.Join(ordner, "zertifikat.pem"), filepath.Join(ordner, "schluessel.pem")
	alle := slices.Clone(ips)
	var schluessel *ecdsa.PrivateKey
	if z, err := tls.LoadX509KeyPair(zd, kd); err == nil && len(z.Certificate) > 0 {
		if x, err := x509.ParseCertificate(z.Certificate[0]); err == nil {
			passt := time.Until(x.NotAfter) > 30*24*time.Hour
			for _, ip := range ips {
				passt = passt && x.VerifyHostname(ip.String()) == nil
			}
			if passt {
				return z, nil
			}
			alle = append(alle, x.IPAddresses...)
			schluessel, _ = z.PrivateKey.(*ecdsa.PrivateKey)
		}
	}
	if schluessel == nil {
		var err error
		if schluessel, err = ecdsa.GenerateKey(elliptic.P256(), rand.Reader); err != nil {
			return tls.Certificate{}, err
		}
	}
	var eindeutig []net.IP
	for _, ip := range alle {
		if !slices.ContainsFunc(eindeutig, ip.Equal) && len(eindeutig) < 20 {
			eindeutig = append(eindeutig, ip)
		}
	}
	nr, _ := rand.Int(rand.Reader, new(big.Int).Lsh(big.NewInt(1), 100))
	name, _ := os.Hostname()
	vorlage := &x509.Certificate{
		SerialNumber: nr, Subject: pkix.Name{CommonName: "usdx_phone " + name},
		NotBefore: time.Now().Add(-24 * time.Hour), NotAfter: time.Now().Add(800 * 24 * time.Hour),
		KeyUsage: x509.KeyUsageDigitalSignature, ExtKeyUsage: []x509.ExtKeyUsage{x509.ExtKeyUsageServerAuth},
		BasicConstraintsValid: true, IPAddresses: eindeutig, DNSNames: []string{"localhost"},
	}
	der, err := x509.CreateCertificate(rand.Reader, vorlage, vorlage, &schluessel.PublicKey, schluessel)
	if err != nil {
		return tls.Certificate{}, err
	}
	kb, err := x509.MarshalECPrivateKey(schluessel)
	if err != nil {
		return tls.Certificate{}, err
	}
	zp := pem.EncodeToMemory(&pem.Block{Type: "CERTIFICATE", Bytes: der})
	kp := pem.EncodeToMemory(&pem.Block{Type: "EC PRIVATE KEY", Bytes: kb})
	if err := schreibeDatei(zd, zp); err != nil {
		melde("Zertifikat nicht gespeichert: %v", err)
	}
	if err := schreibeDatei(kd, kp); err != nil {
		melde("Schlüssel nicht gespeichert: %v", err)
	}
	return tls.X509KeyPair(zp, kp)
}
