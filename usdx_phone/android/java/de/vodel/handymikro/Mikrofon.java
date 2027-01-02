package de.vodel.handymikro;

import android.content.Context;
import android.media.AudioFormat;
import android.media.AudioManager;
import android.media.AudioRecord;
import android.media.AudioTimestamp;
import android.net.wifi.WifiManager;
import android.os.Build;
import android.os.Process;

import java.lang.reflect.Method;
import java.net.DatagramPacket;
import java.net.DatagramSocket;
import java.net.InetAddress;
import java.nio.ByteBuffer;
import java.nio.ByteOrder;

/**
 * Nimmt auf und schickt alle 10 ms ein Paket per UDP an das Hilfsprogramm.
 *
 * Jedes Paket trägt den Aufnahmezeitpunkt seines ersten Werts nach der Uhr des Telefons. Den Unterschied der
 * Uhren misst das Hilfsprogramm mit Fragen, die hier sofort beantwortet werden. So spielt die Laufzeit im WLAN
 * für die Wertung keine Rolle. Gegen Paketverlust enthält jedes Paket zusätzlich die Werte von vor 30 ms.
 */
final class Mikrofon {
    static final int RATE_AUF = 48000, RATE = 24000, WERTE = RATE / 100;

    private final Context ctx;
    private volatile Lauf lauf;
    private volatile boolean stumm;
    private volatile float spitze;

    Mikrofon(Context c) { ctx = c.getApplicationContext(); }

    synchronized void start(String ip, int port, String tokenHex) throws Exception {
        stopp();
        InetAddress a = InetAddress.getByName(ip);
        if (!Netz.heimnetz(a) || tokenHex.length() != 16) throw new IllegalArgumentException("Adresse liegt nicht im Heimnetz");
        byte[] token = new byte[8];
        for (int i = 0; i < 8; i++) token[i] = (byte) Integer.parseInt(tokenHex.substring(2 * i, 2 * i + 2), 16);
        lauf = new Lauf(a, port, token);
        lauf.los();
    }

    synchronized void stopp() {
        Lauf l = lauf;
        lauf = null;
        if (l != null) l.beenden();
        spitze = 0;
    }

    void stumm(boolean s) { stumm = s; }

    /** höchster Ausschlag 0..1 seit der letzten Abfrage */
    float pegel() { float p = spitze; spitze = p * 0.8f; return p; }

    static double uhr() { return System.nanoTime() / 1000.0; } // µs

    /** halbiert die Abtastrate mit Tiefpass, damit hohe Frequenzen nicht als falsche Töne erscheinen */
    static final class Halbierer {
        static final int L = 17;
        private final float[] fir = new float[L], ring = new float[L];
        private int i;
        Halbierer() {
            float s = 0;
            for (int k = 0; k < L; k++) {
                double x = (k - (L - 1) / 2.0) / 2 * 0.9, w = 0.5 - 0.5 * Math.cos(2 * Math.PI * (k + 0.5) / L);
                s += fir[k] = (float) ((x == 0 ? 1 : Math.sin(Math.PI * x) / (Math.PI * x)) * w);
            }
            for (int k = 0; k < L; k++) fir[k] /= s;
        }
        /** ein: gerade Anzahl Werte; aus: halb so viele */
        void rechne(short[] ein, int n, short[] aus) {
            for (int j = 0; j < n; j++) {
                ring[i % L] = ein[j];
                if ((j & 1) == 1) {
                    float v = 0;
                    for (int q = 0; q < L; q++) v += fir[q] * ring[(i - q + 2 * L) % L];
                    aus[j >> 1] = (short) Math.max(-32768, Math.min(32767, Math.round(v)));
                }
                i++;
                if (i >= 1 << 28) i = i % L + L;
            }
        }
        /** Laufzeit des Filters in Werten der Ausgangsrate */
        static final double VERZUG = (L - 1) / 2.0 - 1;
    }

    /** Paket nach der Vorgabe in helfer/server.go: 'U', Kennung, 'H', 1, Nummer, Beginn, Rate, Anzahl, Werte, Kopie */
    static byte[] paket(byte[] token, int lfd, double beginn, short[] werte, short[] alt) {
        ByteBuffer b = ByteBuffer.allocate(9 + 20 + 2 * werte.length + (alt == null ? 0 : 6 + 2 * alt.length)).order(ByteOrder.LITTLE_ENDIAN);
        b.put((byte) 'U').put(token).put((byte) 'H').put((byte) 1).putInt(lfd).putDouble(beginn).putInt(RATE).putShort((short) werte.length);
        for (short w : werte) b.putShort(w);
        if (alt != null) {
            b.putInt(lfd - 3).putShort((short) alt.length);
            for (short w : alt) b.putShort(w);
        }
        return b.array();
    }

    private final class Lauf {
        final InetAddress ziel; final int port; final byte[] token;
        volatile boolean an = true;
        DatagramSocket netz;
        WifiManager.WifiLock wlan;

        Lauf(InetAddress z, int p, byte[] t) { ziel = z; port = p; token = t; }

        void los() throws Exception {
            netz = new DatagramSocket();
            netz.setTrafficClass(0xB8); // bevorzugte Behandlung wie Sprachtelefonie
            WifiManager w = (WifiManager) ctx.getSystemService(Context.WIFI_SERVICE);
            if (w != null) {
                // 4 = WIFI_MODE_FULL_LOW_LATENCY (ab Android 10), sonst volle Leistung: ohne Sperre schläft das WLAN zwischen Paketen
                wlan = w.createWifiLock(Build.VERSION.SDK_INT >= 29 ? 4 : WifiManager.WIFI_MODE_FULL_HIGH_PERF, "usdx_phone");
                wlan.setReferenceCounted(false);
                wlan.acquire();
            }
            new Thread(new Runnable() { public void run() { antworten(); } }, "Uhr").start();
            new Thread(new Runnable() { public void run() { aufnehmen(); } }, "Mikrofon").start();
        }

        void beenden() {
            an = false;
            if (netz != null) netz.close();
            if (wlan != null && wlan.isHeld()) wlan.release();
        }

        void sende(byte[] b) { try { netz.send(new DatagramPacket(b, b.length, ziel, port)); } catch (Exception e) { /* WLAN kurz weg */ } }

        /** meldet sich an und beantwortet die Fragen nach der Uhrzeit */
        void antworten() {
            Process.setThreadPriority(Process.THREAD_PRIORITY_URGENT_AUDIO);
            byte[] hier = ByteBuffer.allocate(11).put((byte) 'U').put(token).put((byte) 'H').put((byte) 4).array();
            byte[] b = new byte[256];
            sende(hier);
            try { netz.setSoTimeout(2000); } catch (Exception e) { /* dann ohne Frist */ }
            while (an) {
                DatagramPacket p = new DatagramPacket(b, b.length);
                try { netz.receive(p); } catch (java.net.SocketTimeoutException e) { sende(hier); continue; } catch (Exception e) { if (an) schlafe(50); continue; }
                double empfangen = uhr();
                if (p.getLength() < 18 || b[0] != 'H' || b[1] != 2 || !p.getAddress().equals(ziel)) continue;
                ByteBuffer a = ByteBuffer.allocate(35).order(ByteOrder.LITTLE_ENDIAN);
                a.put((byte) 'U').put(token).put((byte) 'H').put((byte) 3).put(b, 10, 8).putDouble(empfangen).putDouble(uhr());
                sende(a.array());
            }
        }

        AudioRecord oeffnen() {
            // UNPROCESSED (9) liefert das Mikrofon ohne Klangbearbeitung, sonst ist VOICE_RECOGNITION am nächsten daran
            AudioManager m = (AudioManager) ctx.getSystemService(Context.AUDIO_SERVICE);
            boolean roh = Build.VERSION.SDK_INT >= 24 && "true".equals(m.getProperty("android.media.property.SUPPORT_AUDIO_SOURCE_UNPROCESSED"));
            int klein = AudioRecord.getMinBufferSize(RATE_AUF, AudioFormat.CHANNEL_IN_MONO, AudioFormat.ENCODING_PCM_16BIT);
            for (int quelle : roh ? new int[] {9, 6, 1} : new int[] {6, 1}) {
                try {
                    AudioRecord r = new AudioRecord(quelle, RATE_AUF, AudioFormat.CHANNEL_IN_MONO, AudioFormat.ENCODING_PCM_16BIT, Math.max(klein, 1920));
                    if (r.getState() == AudioRecord.STATE_INITIALIZED) return r;
                    r.release();
                } catch (Exception e) { /* nächste Quelle */ }
            }
            return null;
        }

        private int lfd; // läuft über einen Neustart der Aufnahme weiter, sonst hielte das Spiel die Pakete für veraltet

        /** Bricht die Aufnahme ab (Anruf, Headset gewechselt), beginnt sie von vorn. */
        void aufnehmen() {
            Process.setThreadPriority(Process.THREAD_PRIORITY_URGENT_AUDIO);
            while (an) { aufnehmenBisAbbruch(); if (an) schlafe(500); }
        }

        private void aufnehmenBisAbbruch() {
            AudioRecord r = oeffnen();
            if (r == null) return;
            Method stempel = null; // AudioRecord.getTimestamp gibt es ab Android 7, übersetzt wird gegen Android 6
            try { stempel = AudioRecord.class.getMethod("getTimestamp", AudioTimestamp.class, int.class); } catch (Exception e) { /* Rückfall unten */ }
            AudioTimestamp ts = new AudioTimestamp();
            Halbierer halb = new Halbierer();
            short[] roh = new short[WERTE * 2];
            short[][] alte = new short[4][];
            double[] basis = new double[1000]; // Nullpunkt der Zählung nach der Uhr, aus den letzten 10 s
            java.util.Arrays.fill(basis, Double.MAX_VALUE);
            long gelesen = 0;
            try {
                r.startRecording();
                while (an) {
                    int n = 0;
                    while (n < roh.length && an) {
                        int g = r.read(roh, n, roh.length - n);
                        if (g < 0) throw new IllegalStateException("Aufnahme abgebrochen: " + g);
                        n += g;
                    }
                    if (!an) break;
                    double t = uhr();
                    gelesen += n;
                    double nullpunkt = Double.MAX_VALUE;
                    if (stempel != null && lfd % 10 == 0) try {
                        if ((Integer) stempel.invoke(r, ts, 0) == 0 && ts.nanoTime > 0) // 0 = TIMEBASE_MONOTONIC
                            nullpunkt = ts.nanoTime / 1000.0 - ts.framePosition * 1e6 / RATE_AUF;
                        else if (lfd > 200) stempel = null;
                    } catch (Exception e) { stempel = null; }
                    if (stempel == null) nullpunkt = t - gelesen * 1e6 / RATE_AUF; // spätestes Aufnahmeende = Ankunft
                    basis[lfd % basis.length] = nullpunkt;
                    double b0 = Double.MAX_VALUE;
                    if (stempel != null) {
                        // Zeitstempel des Geräts schwanken leicht: Mittel der letzten Werte
                        double s = 0; int k = 0;
                        for (int i = 0; i < 100 && i <= lfd; i++) { double v = basis[(lfd - i) % basis.length]; if (v != Double.MAX_VALUE) { s += v; k++; } }
                        if (k > 0) b0 = s / k;
                    } else for (double v : basis) if (v < b0) b0 = v;
                    if (b0 == Double.MAX_VALUE) b0 = t - gelesen * 1e6 / RATE_AUF;

                    short[] w = new short[WERTE];
                    halb.rechne(roh, n, w);
                    int max = 0;
                    for (short v : w) max = Math.max(max, Math.abs((int) v));
                    spitze = Math.max(spitze, max / 32768f);
                    double beginn = b0 + (gelesen - n - Halbierer.VERZUG) * 1e6 / RATE_AUF;
                    if (!stumm) sende(paket(token, lfd, beginn, w, lfd >= 3 ? alte[(lfd - 3) & 3] : null));
                    alte[lfd & 3] = w;
                    lfd++;
                }
            } catch (Exception e) {
                android.util.Log.w("usdx_phone", e);
            } finally {
                try { r.stop(); } catch (Exception e) { /* lief nicht */ }
                r.release();
            }
        }

        void schlafe(int ms) { try { Thread.sleep(ms); } catch (InterruptedException e) { /* Ende */ } }
    }
}
