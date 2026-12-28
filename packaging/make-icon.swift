import Cocoa
import CoreGraphics
import CoreText

let outPng = CommandLine.arguments[1]
let size: CGFloat = 1024

let colorSpace = CGColorSpaceCreateDeviceRGB()
guard let ctx = CGContext(
    data: nil,
    width: Int(size),
    height: Int(size),
    bitsPerComponent: 8,
    bytesPerRow: 0,
    space: colorSpace,
    bitmapInfo: CGImageAlphaInfo.premultipliedLast.rawValue
) else {
    fputs("Failed to create CGContext\n", stderr)
    exit(1)
}

ctx.setAllowsAntialiasing(true)
ctx.setShouldAntialias(true)

// Flip to top-left coordinate system for easy SVG-like layout
ctx.translateBy(x: 0, y: size)
ctx.scaleBy(x: 1, y: -1)

// 1. Rounded square background tile (matching KrubOffice 512->1024 scale: inset 16, rx 216)
let tileRect = CGRect(x: 16, y: 16, width: size - 32, height: size - 32)
let tilePath = CGPath(roundedRect: tileRect, cornerWidth: 216, cornerHeight: 216, transform: nil)

ctx.saveGState()
ctx.addPath(tilePath)
ctx.clip()

let bgColors = [
    CGColor(red: 0.576, green: 0.369, blue: 0.949, alpha: 1.0), // #935EF2 bright royal purple
    CGColor(red: 0.357, green: 0.149, blue: 0.690, alpha: 1.0)  // #5B26B0 deep violet
] as CFArray
let bgGrad = CGGradient(colorsSpace: colorSpace, colors: bgColors, locations: [0.0, 1.0])!
ctx.drawLinearGradient(
    bgGrad,
    start: CGPoint(x: 16, y: 16),
    end: CGPoint(x: size * 0.75, y: size - 16),
    options: [.drawsBeforeStartLocation, .drawsAfterEndLocation]
)

// Subtle diagonal glass sheen band
ctx.saveGState()
ctx.setFillColor(CGColor(red: 1, green: 1, blue: 1, alpha: 0.06))
ctx.beginPath()
ctx.move(to: CGPoint(x: 0, y: size * 0.25))
ctx.addLine(to: CGPoint(x: size * 0.65, y: 0))
ctx.addLine(to: CGPoint(x: size, y: 0))
ctx.addLine(to: CGPoint(x: 0, y: size * 0.62))
ctx.closePath()
ctx.fillPath()
ctx.restoreGState()

ctx.restoreGState()

// Inner border stroke (matching kaekrub.svg)
let innerRect = CGRect(x: 26, y: 26, width: size - 52, height: size - 52)
let innerPath = CGPath(roundedRect: innerRect, cornerWidth: 206, cornerHeight: 206, transform: nil)
ctx.addPath(innerPath)
ctx.setStrokeColor(CGColor(red: 1, green: 1, blue: 1, alpha: 0.24))
ctx.setLineWidth(4)
ctx.strokePath()

// Top-left specular highlight arc
ctx.beginPath()
ctx.move(to: CGPoint(x: 96, y: 256))
ctx.addQuadCurve(to: CGPoint(x: 256, y: 96), control: CGPoint(x: 96, y: 96))
ctx.addLine(to: CGPoint(x: 676, y: 96))
ctx.setStrokeColor(CGColor(red: 1, green: 1, blue: 1, alpha: 0.18))
ctx.setLineWidth(6)
ctx.setLineCap(.round)
ctx.strokePath()

// 2. Load Sarabun Bold (or fallback to Thonburi-Bold) and get glyph path for "ว"
func loadFont(size fontSize: CGFloat) -> CTFont {
    let candidates = [
        "/Users/chanon/dev/KrubOffice/wt-ui-polish-khian/dist/web/fonts/Sarabun-SemiBold.ttf",
        "/Users/chanon/dev/KrubOffice/khiankrub/dist/web/fonts/Sarabun-SemiBold.ttf",
        "/Library/Fonts/THSarabunNew Bold.ttf",
        "/Users/chanon/Library/Fonts/THSarabunNew Bold.ttf"
    ]
    for path in candidates where FileManager.default.fileExists(atPath: path) {
        let url = URL(fileURLWithPath: path) as CFURL
        if let descs = CTFontManagerCreateFontDescriptorsFromURL(url) as? [CTFontDescriptor], let d = descs.first {
            return CTFontCreateWithFontDescriptor(d, fontSize, nil)
        }
    }
    return CTFontCreateWithName("Thonburi-Bold" as CFString, fontSize, nil)
}

let font = loadFont(size: 740)
let attrStr = NSAttributedString(string: "ว", attributes: [kCTFontAttributeName as NSAttributedString.Key: font])
let line = CTLineCreateWithAttributedString(attrStr)
let runs = CTLineGetGlyphRuns(line) as! [CTRun]
let run = runs[0]
var glyph: CGGlyph = 0
CTRunGetGlyphs(run, CFRange(location: 0, length: 1), &glyph)
guard let rawGlyphPath = CTFontCreatePathForGlyph(font, glyph, nil) else {
    fputs("Failed to get glyph path for ว\n", stderr)
    exit(1)
}

// Compute bounding box and center the glyph cleanly on the 1024x1024 tile
let rawBounds = rawGlyphPath.boundingBoxOfPath
let targetHeight: CGFloat = 620
let scale = targetHeight / rawBounds.height
let scaledW = rawBounds.width * scale
let scaledH = rawBounds.height * scale

// Note: rawGlyphPath is in y-up coordinates, our context is y-down, so flip Y to draw "ว" right-side up (head at bottom-right, arc at top)
var transform = CGAffineTransform.identity
transform = transform.translatedBy(
    x: (size - scaledW) / 2 - rawBounds.minX * scale,
    y: (size + scaledH) / 2 + rawBounds.minY * scale - 10
)
transform = transform.scaledBy(x: scale, y: -scale)

guard let glyphPath = rawGlyphPath.copy(using: &transform) else {
    fputs("Failed to transform glyph path\n", stderr)
    exit(1)
}

// Drop shadow under gold glass letter
ctx.saveGState()
ctx.setShadow(offset: CGSize(width: 0, height: 18), blur: 22, color: CGColor(red: 0.12, green: 0.03, blue: 0.24, alpha: 0.45))
ctx.addPath(glyphPath)
ctx.setFillColor(CGColor(red: 0.85, green: 0.62, blue: 0.08, alpha: 1.0))
ctx.fillPath()
ctx.restoreGState()

// Gold glass gradient fill
ctx.saveGState()
ctx.addPath(glyphPath)
ctx.clip()

let goldColors = [
    CGColor(red: 1.000, green: 0.953, blue: 0.729, alpha: 1.0), // #FFF3BA
    CGColor(red: 1.000, green: 0.820, blue: 0.239, alpha: 1.0), // #FFD13D
    CGColor(red: 0.910, green: 0.639, blue: 0.031, alpha: 1.0), // #E8A308
    CGColor(red: 1.000, green: 0.902, blue: 0.541, alpha: 1.0), // #FFE68A
    CGColor(red: 0.890, green: 0.596, blue: 0.027, alpha: 1.0), // #E39807
    CGColor(red: 1.000, green: 0.863, blue: 0.322, alpha: 1.0)  // #FFDC52
] as CFArray
let goldLocs: [CGFloat] = [0.0, 0.24, 0.48, 0.55, 0.79, 1.0]
let goldGrad = CGGradient(colorsSpace: colorSpace, colors: goldColors, locations: goldLocs)!
let gBox = glyphPath.boundingBoxOfPath
ctx.drawLinearGradient(
    goldGrad,
    start: CGPoint(x: gBox.minX, y: gBox.minY),
    end: CGPoint(x: gBox.maxX * 0.95, y: gBox.maxY),
    options: [.drawsBeforeStartLocation, .drawsAfterEndLocation]
)
ctx.restoreGState()

// Crisp metallic gold edge stroke
ctx.saveGState()
ctx.addPath(glyphPath)
ctx.setStrokeColor(CGColor(red: 1.0, green: 0.96, blue: 0.80, alpha: 0.85))
ctx.setLineWidth(6)
ctx.setLineJoin(.round)
ctx.strokePath()
ctx.restoreGState()

guard let cgImg = ctx.makeImage() else {
    fputs("Failed to create CGImage\n", stderr)
    exit(1)
}
let rep = NSBitmapImageRep(cgImage: cgImg)
guard let pngData = rep.representation(using: .png, properties: [:]) else {
    fputs("Failed to encode PNG\n", stderr)
    exit(1)
}
try pngData.write(to: URL(fileURLWithPath: outPng))
print("Wrote \(outPng)")
