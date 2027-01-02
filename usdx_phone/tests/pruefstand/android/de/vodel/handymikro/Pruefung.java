package de.vodel.handymikro;
/** Läuft mit den echten Klassen Mikrofon und Netz gegen das Hilfsprogramm. Aufruf: Port, Kennung, Sekunden */
public class Pruefung {
    public static void main(String[] a) throws Exception {
        System.out.println("SUCHE " + Netz.suchen());
        try { new Mikrofon(new android.content.Context()).start("8.8.8.8", 1, a[1]); System.out.println("FREMD offen"); } catch (IllegalArgumentException e) { System.out.println("FREMD abgelehnt"); }
        Mikrofon m = new Mikrofon(new android.content.Context());
        m.start("127.0.0.1", Integer.parseInt(a[0]), a[1]); Thread.sleep(Integer.parseInt(a[2]) * 1000L);
        System.out.println("BEGINN " + android.media.AudioRecord.beginn / 1000 + " PEGEL " + m.pegel()); m.stopp(); Thread.sleep(200); System.exit(0);
    }
}
