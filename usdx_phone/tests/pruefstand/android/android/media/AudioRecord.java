package android.media;
/** Nachgestelltes Mikrofon: Sinus 440 Hz, alle 500 ms ein Knack als Zeitmarke. Liefert den Ton 20 ms verspätet wie echte Geräte. */
public class AudioRecord {
    public static final int STATE_INITIALIZED = 1; public static volatile long beginn; long gelesen;
    public AudioRecord(int q, int r, int k, int f, int b) { } public static int getMinBufferSize(int r, int k, int f) { return 1920; }
    public int getState() { return 1; } public void release() { } public void stop() { }
    public void startRecording() { beginn = System.nanoTime(); }
    public int read(short[] z, int ab, int n) {
        long fertig = beginn + (gelesen + n) * 1000000000L / 48000 + 20000000L; long w;
        while ((w = fertig - System.nanoTime()) > 0) try { Thread.sleep(w / 1000000, (int) (w % 1000000)); } catch (InterruptedException e) { }
        for (int i = 0; i < n; i++, gelesen++) z[ab + i] = (short) ((gelesen % 24000 < 480 ? 28000 : 9000) * Math.sin(2 * Math.PI * 440 * gelesen / 48000));
        return n;
    }
    public int getTimestamp(AudioTimestamp t, int basis) { t.framePosition = gelesen; t.nanoTime = beginn + gelesen * 1000000000L / 48000; return Boolean.getBoolean("ohneStempel") ? -3 : 0; }
}
