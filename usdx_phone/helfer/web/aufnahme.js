// Läuft im Audio-Thread des Browsers: halbiert die Abtastrate (mit Tiefpass) und
// schickt alle 20 ms einen Block 16-Bit-Werte samt Nummer des ersten Werts.
class Aufnahme extends AudioWorkletProcessor {
  constructor() {
    super();
    this.teiler = sampleRate > 32000 ? Math.max(2, Math.round(sampleRate / 24000)) : 1;
    this.rate = sampleRate / this.teiler;
    this.block = new Int16Array(Math.round(this.rate / 50));
    this.n = 0; this.i = 0;
    // Tiefpass: gefensterter Sinc, 8 Stützstellen je Teiler
    const l = this.teiler * 8 + 1, m = (l - 1) / 2;
    this.fir = new Float32Array(l);
    let s = 0;
    for (let k = 0; k < l; k++) {
      const x = (k - m) / this.teiler * 0.9;
      const w = 0.5 - 0.5 * Math.cos(2 * Math.PI * (k + 0.5) / l);
      s += this.fir[k] = (x ? Math.sin(Math.PI * x) / (Math.PI * x) : 1) * w;
    }
    for (let k = 0; k < l; k++) this.fir[k] /= s;
    if (this.teiler === 1) this.fir = Float32Array.of(1);
    this.ring = new Float32Array(this.fir.length);
    this.versatz = (this.fir.length - 1) / 2; // Laufzeit des Filters
  }
  process(eingang) {
    const k = eingang[0][0];
    if (!k) return true;
    const L = this.fir.length;
    for (let j = 0; j < k.length; j++) {
      this.ring[this.i % L] = k[j];
      if (this.i % this.teiler === 0) {
        let v = 0;
        for (let q = 0; q < L; q++) v += this.fir[q] * this.ring[(this.i - q + L * 2) % L];
        if (this.n === 0) this.start = currentFrame + j - this.versatz;
        this.block[this.n++] = Math.max(-32768, Math.min(32767, Math.round(v * 32767)));
        if (this.n === this.block.length) {
          const b = this.block.slice();
          this.port.postMessage({ start: this.start, ende: currentFrame + j + 1, rate: this.rate, b: b.buffer }, [b.buffer]);
          this.n = 0;
        }
      }
      this.i++;
    }
    return true;
  }
}
registerProcessor('aufnahme', Aufnahme);
