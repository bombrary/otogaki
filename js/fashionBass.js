import { CacheStorage, Sampler } from "smplr";

// Karoryfer Samples「Fashionbass」（CC0-1.0）
// https://github.com/sfzinstruments/karoryfer.fashionbass
const BASE_URL = "https://raw.githubusercontent.com/sfzinstruments/karoryfer.fashionbass/master/notes/";

// fashionbass_clean.sfz の <group> から転記した音域表（lokey / hikey / pitch_keycenter）。
const RANGES = [
  { name: "gb0", lokey: 12, hikey: 19, keycenter: 18 },
  { name: "a0", lokey: 20, hikey: 22, keycenter: 21 },
  { name: "c1", lokey: 23, hikey: 24, keycenter: 24 },
  { name: "d1", lokey: 25, hikey: 27, keycenter: 26 },
  { name: "f1", lokey: 28, hikey: 30, keycenter: 29 },
  { name: "ab1", lokey: 31, hikey: 33, keycenter: 32 },
  { name: "b1", lokey: 34, hikey: 36, keycenter: 35 },
  { name: "d2", lokey: 37, hikey: 39, keycenter: 38 },
  { name: "f2", lokey: 40, hikey: 42, keycenter: 41 },
  { name: "ab2", lokey: 43, hikey: 45, keycenter: 44 },
  { name: "b2", lokey: 46, hikey: 48, keycenter: 47 },
  { name: "d3", lokey: 49, hikey: 51, keycenter: 50 },
  { name: "f3", lokey: 52, hikey: 54, keycenter: 53 },
  { name: "ab3", lokey: 55, hikey: 57, keycenter: 56 },
  { name: "b3", lokey: 58, hikey: 60, keycenter: 59 },
  { name: "d4", lokey: 61, hikey: 63, keycenter: 62 },
  { name: "f4", lokey: 64, hikey: 66, keycenter: 65 },
  { name: "ab4", lokey: 67, hikey: 68, keycenter: 68 },
  { name: "a4", lokey: 69, hikey: 72, keycenter: 69 },
];

// 読み込む層。元は pp/p/mf/f/ff の 5 層だが、pp と ff は読み込まず p / f にまとめる。
// maxVelocity 以下のベロシティをその層で鳴らす（sfz の境界: p 41〜65、mf 66〜85、f 86〜）。
const LAYERS = [
  { name: "p", maxVelocity: 65 },
  { name: "mf", maxVelocity: 85 },
  { name: "f", maxVelocity: 127 },
];

// ラウンドロビンは rr1 だけ。
const ROUND_ROBIN = "rr1";

function sampleUrls() {
  const urls = {};
  for (const range of RANGES) {
    for (const layer of LAYERS) {
      urls[`${range.name}_${layer.name}`] = `${BASE_URL}${range.name}_${layer.name}_${ROUND_ROBIN}.wav`;
    }
  }
  return urls;
}

// smplr 0.16 の Sampler に URL 表を渡すと、全ファイルの到着を待たずに load が解決する
// （createAudioBuffersLoader が Promise.all([配列]) と配列を一段余計に包んでいる）。
// 読込完了を正しく待つため、ローダ関数を自前で渡す。
function loadSamples(storage) {
  return async (context, buffers) => {
    await Promise.all(
      Object.entries(sampleUrls()).map(async ([name, url]) => {
        const response = await storage.fetch(url);
        if (response.status !== 200) {
          console.warn("[fashionBass] sample load failed:", response.status, url);
          return;
        }
        buffers[name] = await context.decodeAudioData(await response.arrayBuffer());
      })
    );
  };
}

function rangeFor(note) {
  const first = RANGES[0];
  const last = RANGES[RANGES.length - 1];
  if (note < first.lokey) return first;
  if (note > last.hikey) return last;
  return RANGES.find((r) => r.lokey <= note && note <= r.hikey) ?? last;
}

function layerFor(velocity) {
  return LAYERS.find((l) => velocity <= l.maxVelocity) ?? LAYERS[LAYERS.length - 1];
}

export class FashionBass {
  constructor(ctx, options = {}) {
    const storage = options.storage ?? new CacheStorage("otogaki-samples");
    this.sampler = new Sampler(ctx, {
      ...options,
      buffers: loadSamples(storage),
      decayTime: 0.15, // sfz の ampeg_release=0.150 に合わせる
      storage,
    });
    this.load = this.sampler.load.then(() => this);
  }

  get output() {
    return this.sampler.output;
  }

  start(sample) {
    const range = rangeFor(sample.note);
    const layer = layerFor(sample.velocity ?? 100);
    return this.sampler.start({
      ...sample,
      note: `${range.name}_${layer.name}`,
      detune: (sample.note - range.keycenter) * 100 + (sample.detune ?? 0),
    });
  }

  stop(sample) {
    return this.sampler.stop(sample);
  }

  disconnect() {
    return this.sampler.disconnect();
  }
}
