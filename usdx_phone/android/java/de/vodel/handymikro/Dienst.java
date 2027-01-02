package de.vodel.handymikro;

import android.app.Notification;
import android.app.NotificationManager;
import android.app.PendingIntent;
import android.app.Service;
import android.content.Context;
import android.content.Intent;
import android.net.wifi.WifiManager;
import android.os.Build;
import android.os.IBinder;
import android.os.PowerManager;

/**
 * Hält App, Verbindung und Mikrofon am Leben, wenn der Bildschirm aus ist oder eine andere App vorn liegt.
 *
 * Android erlaubt das nur mit sichtbarer Benachrichtigung („Vordergrunddienst“). Der Dienst tut selbst nichts:
 * Verbindung und Anzeige bleiben im WebView, die Aufnahme in Mikrofon.java. Er beginnt mit der Verbindung zum
 * Spiel, solange die App vorn ist, und endet mit der App oder wenn das Spiel zehn Minuten nicht erreichbar war.
 */
public class Dienst extends Service {
    static final String ENDE = "ende";
    private static final int NUMMER = 1, ART_GERAET = 16, ART_MIKROFON = 128; // ServiceInfo.FOREGROUND_SERVICE_TYPE_...
    /** der laufende Dienst, sonst null */
    static volatile Dienst laeuft;
    /** Die Activity, zu der Verbindung und Aufnahme gehören */
    static MainActivity app;

    private PowerManager.WakeLock wach;
    private WifiManager.WifiLock wlan;

    @Override public IBinder onBind(Intent i) { return null; }

    @Override public int onStartCommand(Intent i, int f, int nr) {
        MainActivity a = app;
        if (a == null || i != null && ENDE.equals(i.getAction())) {
            if (a != null) a.finish();
            if (laeuft == null) try { nachVorn(false, ART_GERAET); } catch (Exception e) { /* endet ohnehin */ }
            stopSelf();
            return START_NOT_STICKY;
        }
        if (!zeigen(a.singt())) stopSelf();
        return START_NOT_STICKY;
    }

    /** Aktualisiert Benachrichtigung und Rechte. Das Recht am Mikrofon gibt Android nur, wenn die App gerade vorn ist. */
    boolean zeigen(boolean singt) {
        boolean mikro = app != null && app.mikroErlaubt();
        try { nachVorn(singt, mikro ? ART_GERAET | ART_MIKROFON : ART_GERAET); }
        catch (Exception e) {
            android.util.Log.w("usdx_phone", e);
            if (laeuft != null) return true; // lief schon, bleibt wie es war
            try { nachVorn(singt, ART_GERAET); } catch (Exception e2) { return false; }
        }
        if (laeuft == null) {
            PowerManager p = (PowerManager) getSystemService(Context.POWER_SERVICE);
            wach = p.newWakeLock(PowerManager.PARTIAL_WAKE_LOCK, "usdx_phone:dienst");
            wach.setReferenceCounted(false);
            wach.acquire();
            WifiManager w = (WifiManager) getApplicationContext().getSystemService(Context.WIFI_SERVICE);
            if (w != null) {
                wlan = w.createWifiLock(WifiManager.WIFI_MODE_FULL_HIGH_PERF, "usdx_phone:dienst");
                wlan.setReferenceCounted(false);
                wlan.acquire();
            }
            laeuft = this;
        }
        return true;
    }

    // Kanal (ab Android 8), Dienstart (ab Android 10) und Sofortanzeige (ab Android 12) fehlen in den Schnittstellen von Android 6
    private void nachVorn(boolean singt, int art) throws Exception {
        NotificationManager m = (NotificationManager) getSystemService(Context.NOTIFICATION_SERVICE);
        Notification.Builder b = new Notification.Builder(this);
        if (Build.VERSION.SDK_INT >= 26) {
            Class<?> k = Class.forName("android.app.NotificationChannel");
            Object kanal = k.getConstructor(String.class, CharSequence.class, int.class).newInstance("verbindung", "Verbindung zum Spiel", 2); // IMPORTANCE_LOW: ohne Ton
            k.getMethod("setShowBadge", boolean.class).invoke(kanal, false);
            NotificationManager.class.getMethod("createNotificationChannel", k).invoke(m, kanal);
            Notification.Builder.class.getMethod("setChannelId", String.class).invoke(b, "verbindung");
        }
        if (Build.VERSION.SDK_INT >= 31) Notification.Builder.class.getMethod("setForegroundServiceBehavior", int.class).invoke(b, 1);
        int fest = PendingIntent.FLAG_UPDATE_CURRENT | 0x04000000; // FLAG_IMMUTABLE
        PendingIntent auf = PendingIntent.getActivity(this, 0, new Intent(this, MainActivity.class).addFlags(Intent.FLAG_ACTIVITY_NEW_TASK | Intent.FLAG_ACTIVITY_SINGLE_TOP), fest);
        PendingIntent zu = PendingIntent.getService(this, 1, new Intent(this, Dienst.class).setAction(ENDE), fest);
        b.setSmallIcon(R.drawable.mikro).setColor(0xfff2661c).setContentTitle("UltraStar Deluxe")
            .setContentText(singt ? "Mikrofon ist an und mit dem Spiel verbunden" : "Mit dem Spiel verbunden")
            .setContentIntent(auf).setOngoing(true).setShowWhen(false).setVisibility(Notification.VISIBILITY_PUBLIC)
            .setCategory(Notification.CATEGORY_SERVICE)
            .addAction(new Notification.Action.Builder(null, "Beenden", zu).build());
        Notification n = b.build();
        if (Build.VERSION.SDK_INT >= 29) try {
            Service.class.getMethod("startForeground", int.class, Notification.class, int.class).invoke(this, NUMMER, n, Build.VERSION.SDK_INT >= 30 ? art : ART_GERAET);
        } catch (java.lang.reflect.InvocationTargetException e) {
            throw e.getCause() instanceof Exception ? (Exception) e.getCause() : e;
        } else startForeground(NUMMER, n);
    }

    /** App aus der Übersicht gewischt */
    @Override public void onTaskRemoved(Intent i) { if (app != null) app.finish(); stopSelf(); }

    @Override public void onDestroy() {
        laeuft = null;
        if (wach != null && wach.isHeld()) wach.release();
        if (wlan != null && wlan.isHeld()) wlan.release();
        if (app != null) app.dienstEndet();
        super.onDestroy();
    }
}
