// Copyright 2026 Ibzan Hyena
// This project (and this file) is licensed under the MIT License.
// See the LICENSE file in the project root, or distributed with this software,
// for more information.

open System.IO
open SixLabors.ImageSharp
open SixLabors.ImageSharp.Formats
open SixLabors.ImageSharp.Formats.Bmp
open SixLabors.ImageSharp.Formats.Gif
open SixLabors.ImageSharp.Formats.Jpeg
open SixLabors.ImageSharp.Formats.Pbm
open SixLabors.ImageSharp.Formats.Png
open SixLabors.ImageSharp.Formats.Qoi
open SixLabors.ImageSharp.Formats.Tga
open SixLabors.ImageSharp.Formats.Tiff
open SixLabors.ImageSharp.Formats.Webp
open SixLabors.ImageSharp.PixelFormats
open SixLabors.ImageSharp.Processing

/// Size of the long side of the output sticker, in pixels.
[<Literal>]
let outputSize = 512

/// The transparent border around the content, as a fraction of the output size (512 / 40 = 12.8px).
[<Literal>]
let borderFraction = 1.0 / 40.0

/// Command-line flag that opts in to reading TIFF files.
[<Literal>]
let allowTiffFlag = "--allow-tiff"

/// Every format ImageSharp supports except TIFF. ImageSharp 3.1 has unpatched memory-safety bugs in its TIFF codec
/// (GHSA-v76p-62qx-wwq2, GHSA-jjfr-hcj7-qf5w, GHSA-wmxv-xphr-5c9g), and the fixed versions need a license key to build.
let configurationWithoutTiff =
    Configuration(
        PngConfigurationModule(),
        JpegConfigurationModule(),
        WebpConfigurationModule(),
        GifConfigurationModule(),
        BmpConfigurationModule(),
        TgaConfigurationModule(),
        PbmConfigurationModule(),
        QoiConfigurationModule()
    )

/// Finds the smallest rectangle containing every non-transparent pixel, or None if the image is fully transparent.
let tryFindContent (im: Image<Rgba32>) : Rectangle option =
    // work with a bunch of pointers, via ref, so we can pass them into
    // the ProcessPixelRows lambda
    let left = ref System.Int32.MaxValue
    let right = ref -1
    let top = ref -1
    let bottom = ref -1

    im.ProcessPixelRows(fun accessor ->
        for y in 0 .. accessor.Height - 1 do
            let row = accessor.GetRowSpan y

            let mutable first = 0
            while first < row.Length && row[first].A = 0uy do
                first <- first + 1

            if first < row.Length then
                let mutable last = row.Length - 1
                while row[last].A = 0uy do
                    last <- last - 1

                if top.Value < 0 then top.Value <- y
                bottom.Value <- y
                left.Value <- min left.Value first
                right.Value <- max right.Value last)

    if top.Value < 0 then
        None
    else
        Some(Rectangle(left.Value, top.Value, right.Value - left.Value + 1, bottom.Value - top.Value + 1))

type DesiredAspectRatio =
    | Square
    | Wide
    | Tall

    static member Create(content: Rectangle) =
        let w = double content.Width
        let h = double content.Height
        // If vertical size is much greater than horizontal, then tall
        // If horizontal size is much greater than vertical, then wide
        // Otherwise, square
        if h > w * 1.1 then Tall
        elif w > h * 1.1 then Wide
        else Square

    member this.ResizeWidth() =
        match this with
        | Square
        | Wide -> outputSize
        | Tall -> 0

    member this.ResizeHeight() =
        match this with
        | Square
        | Tall -> outputSize
        | Wide -> 0

    /// The region of the source image to use as the final sticker (content + border)
    member this.CropRectangle(content: Rectangle) =
        let longSide = max content.Width content.Height
        // After resizing, longSide + 2 * border becomes outputSize. For the border to be borderFraction of the output,
        // border = (longSide + 2 * border) * borderFraction, i.e. border = longSide * f / (1 - 2f).
        let border =
            int (round (double longSide * borderFraction / (1.0 - 2.0 * borderFraction)))

        match this with
        | Square ->
            let side = longSide + 2 * border
            Rectangle(content.X - (side - content.Width) / 2, content.Y - (side - content.Height) / 2, side, side)
        | Wide
        | Tall -> Rectangle(content.X - border, content.Y - border, content.Width + 2 * border, content.Height + 2 * border)

let processFile (configuration: Configuration) (inputPath: string) (outputPath: string) =
    use im = Image.Load<Rgba32>(DecoderOptions(Configuration = configuration), inputPath)

    match tryFindContent im with
    | None -> false
    | Some content ->
        let dar = DesiredAspectRatio.Create content
        let crop = dar.CropRectangle content

        // Copy the crop region onto a transparent canvas. Any part of the region outside the source stays transparent,
        // so no separate padding step is needed.
        use sticker = new Image<Rgba32>(configuration, crop.Width, crop.Height)

        sticker.Mutate(fun ctx ->
            ctx
                .DrawImage(im, Point(-crop.X, -crop.Y), PixelColorBlendingMode.Normal, PixelAlphaCompositionMode.Src, 1.0f)
                .Resize(dar.ResizeWidth(), dar.ResizeHeight())
            |> ignore<IImageProcessingContext>)

        sticker.Save outputPath
        true

[<EntryPoint>]
let main argv =
    let allowTiff = argv |> Array.contains allowTiffFlag
    let configuration = if allowTiff then Configuration.Default else configurationWithoutTiff
    let mutable exitCode = 0

    for path in argv |> Array.filter ((<>) allowTiffFlag) do
        // Detecting the format only reads the file header, so it is safe to do with TIFF support enabled.
        if not allowTiff && (Image.DetectFormat path :? TiffFormat) then
            eprintfn
                $"Skipping %s{path}: TIFF files are disabled because of unpatched security bugs in ImageSharp's TIFF support. Pass %s{allowTiffFlag} to read them anyway, only for files you trust."
            exitCode <- 1
        else
            let outputDir = Path.Combine(Path.GetDirectoryName(path), "StickerPlaner")
            Directory.CreateDirectory outputDir |> ignore
            let outputPath = Path.Combine(outputDir, Path.GetFileName(path))

            if not (processFile configuration path outputPath) then
                eprintfn $"Skipping %s{path}: image is fully transparent"

    exitCode
