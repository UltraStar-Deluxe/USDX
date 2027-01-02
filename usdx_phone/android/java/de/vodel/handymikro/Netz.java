package de.vodel.handymikro;

import java.net.DatagramPacket;
import java.net.DatagramSocket;
import java.net.Inet4Address;
import java.net.InetAddress;
import java.net.InterfaceAddress;
import java.net.NetworkInterface;
import java.net.SocketTimeoutException;
import java.nio.charset.Charset;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;

import org.json.JSONArray;
import org.json.JSONObject;

/** Sucht das Spiel im WLAN: Rundruf „HANDYMIKRO?“ an die Ports, die das Hilfsprogramm belegen kann. */
final class Netz {
    static final int ERSTER_PORT = 8050;
    private static final Charset UTF8 = Charset.forName("UTF-8");

    private Netz() { }

    /** Nur Geräte im Heimnetz, nie eine öffentliche Adresse. */
    static boolean heimnetz(InetAddress a) {
        return a instanceof Inet4Address && (a.isSiteLocalAddress() || a.isLoopbackAddress() || a.isLinkLocalAddress());
    }

    static List<InetAddress> rundrufAdressen() {
        List<InetAddress> liste = new ArrayList<>();
        try {
            for (NetworkInterface k : Collections.list(NetworkInterface.getNetworkInterfaces())) {
                if (!k.isUp() || k.isLoopback()) continue;
                for (InterfaceAddress a : k.getInterfaceAddresses())
                    if (a.getBroadcast() != null && heimnetz(a.getAddress())) liste.add(a.getBroadcast());
            }
        } catch (Exception e) { /* kein Netz: leere Liste */ }
        return liste;
    }

    /** Dauert etwa 1,5 s. Ergebnis: JSON-Liste mit name, ip, port. */
    static JSONArray suchen() {
        JSONArray gefunden = new JSONArray();
        byte[] frage = "HANDYMIKRO?".getBytes(UTF8);
        try (DatagramSocket s = new DatagramSocket()) {
            s.setBroadcast(true);
            s.setSoTimeout(250);
            List<String> schon = new ArrayList<>();
            long ende = System.nanoTime() + 1500000000L;
            for (int runde = 0; System.nanoTime() < ende; runde++) {
                if (runde % 2 == 0)
                    for (InetAddress a : rundrufAdressen())
                        for (int p = ERSTER_PORT; p < ERSTER_PORT + 20; p += 2)
                            try { s.send(new DatagramPacket(frage, frage.length, a, p)); } catch (Exception e) { break; }
                byte[] b = new byte[1024];
                try {
                    while (true) {
                        DatagramPacket p = new DatagramPacket(b, b.length);
                        s.receive(p);
                        if (!heimnetz(p.getAddress())) continue;
                        JSONObject o = new JSONObject(new String(p.getData(), 0, p.getLength(), UTF8));
                        String ip = p.getAddress().getHostAddress();
                        int port = o.getInt("port");
                        if (o.has("handymikro") && port > 0 && port < 65536 && !schon.contains(ip)) {
                            schon.add(ip);
                            gefunden.put(new JSONObject().put("name", o.optString("name", ip)).put("ip", ip).put("port", port));
                        }
                    }
                } catch (SocketTimeoutException e) { /* nächste Runde */ }
                catch (org.json.JSONException e) { /* fremde Antwort */ }
            }
        } catch (Exception e) { /* kein Netz */ }
        return gefunden;
    }
}
