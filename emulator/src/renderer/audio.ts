// Plays the sound chip's samples on the computer's speakers.
import type { Ay38910 } from '../emu/ay38910';

/** Sound kept ready ahead of the speaker, so an uneven frame doesn't leave a gap. */
const LEAD = 0.09;
/** More than this ahead: drop samples rather than let the sound lag behind. */
const MAX_LEAD = 0.16;

export class AudioOut {
  private ctx: AudioContext | null = null;
  private gain: GainNode | null = null;
  /** Where the next samples go, in samples on the context's clock. */
  private next = 0;
  private level = 0.5;

  /** 0 to 1. */
  get volume(): number { return this.level; }
  set volume(v: number) {
    this.level = Math.min(1, Math.max(0, v));
    if (this.gain) this.gain.gain.value = this.level * this.level; // squared: even steps to the ear
  }

  /** Call after the machine ran: `speed` is the emulation speed, or 'max' for no sound. */
  pump(chip: Ay38910 | undefined, speed: number | 'max'): void {
    if (!chip) return;
    if (speed === 'max') { chip.setOutput(0); return; }
    if (!this.ctx) {
      // Opened with the machine: the sound device takes a moment to start.
      this.ctx = new AudioContext();
      this.gain = this.ctx.createGain();
      this.gain.connect(this.ctx.destination);
      this.volume = this.level;
    }
    const ctx = this.ctx, rate = ctx.sampleRate;
    const samples = chip.takeSamples();
    const lead = this.next / rate - ctx.currentTime;
    // The screen's clock and the sound card's drift apart: up to 0.2% faster or slower evens it out.
    const trim = lead > 0 ? Math.min(0.002, Math.max(-0.002, (LEAD - lead) * 0.05)) : 0;
    chip.setOutput(rate * (1 + trim), speed);
    if (ctx.state === 'suspended') void ctx.resume();
    if (samples.length === 0 || ctx.currentTime === 0) return;
    if (lead > MAX_LEAD) return;
    if (this.next / rate < ctx.currentTime + 0.005) this.next = Math.ceil((ctx.currentTime + LEAD) * rate);
    const buffer = ctx.createBuffer(1, samples.length, rate);
    buffer.copyToChannel(Float32Array.from(samples), 0);
    const src = ctx.createBufferSource();
    src.buffer = buffer;
    src.connect(this.gain!);
    src.start(this.next / rate);
    this.next += samples.length;
  }
}
