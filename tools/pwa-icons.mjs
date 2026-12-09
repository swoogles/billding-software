// Makes an app's PNG icons from its icon.svg, for platform/pwa's WebApp:
//
//   node tools/pwa-icons.mjs apps/<app>/server/src/main/resources/<folder> '#7a4bd1'
//
// The color fills behind the icon where the phone crops it (Android's round "maskable" icon) or
// shows no transparency (iOS). Use the icon's own background color. Needs Playwright
// (`npm i -g playwright && npx playwright install chromium`, or any project that has it).
import { chromium } from 'playwright'
import fs from 'node:fs'
import path from 'node:path'

const [folder, color] = process.argv.slice(2)
if (!folder || !color) {
  console.error("usage: node tools/pwa-icons.mjs <resources folder with icon.svg> '<background color>'")
  process.exit(2)
}
const svg = fs.readFileSync(path.join(folder, 'icon.svg'))
const out = path.join(folder, 'icons')
fs.mkdirSync(out, { recursive: true })

// pad: how much of each side is left to the background.
const jobs = [
  { file: 'icon-192.png', size: 192, pad: 0, bg: 'transparent' },
  { file: 'icon-512.png', size: 512, pad: 0, bg: 'transparent' },
  { file: 'maskable-512.png', size: 512, pad: 0.1, bg: color },
  { file: 'apple-touch-180.png', size: 180, pad: 0, bg: color },
]

const browser = await chromium.launch()
const page = await browser.newPage()
for (const j of jobs) {
  const inner = Math.round(j.size * (1 - 2 * j.pad))
  await page.setViewportSize({ width: j.size, height: j.size })
  await page.setContent(`<html><body style="margin:0;background:${j.bg}"><div style="width:${j.size}px;height:${j.size}px;display:flex;align-items:center;justify-content:center"><img style="width:${inner}px;height:${inner}px" src="data:image/svg+xml;base64,${svg.toString('base64')}"></div></body></html>`)
  await page.waitForTimeout(100)
  await page.screenshot({ path: path.join(out, j.file), omitBackground: j.bg === 'transparent' })
  console.log('wrote', path.join(out, j.file))
}
await browser.close()
