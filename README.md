# Part One: Noise

I used ChatGPT for this part because it was free and readily available in my browser.

## Getting Deterministic Arbitrary Values
I'm using the built-in Lisp hashing function, sxhash, to turn coordinate pairs into well-scattered pseuodorandom numbers.

## Grid-based Noise
In the file labeled `noise/basic-grid-noise.lisp`. This simple algorithm takes a floating-point coordinate, calculates noise values for the surrounding integer coordinates, and interpolates between those values based on how close the original coordinate is to each one.

## Classic Perlin
Follows the same general principles as the grid-based noise but uses *much* more complicated interpolation involving gradients and exponential functions. See the `noise/perlin.lisp` file.

## Voronoi Noise
This cool-sounding noise generates cellular patterns by randomly placing points in a grid around the queried coordinate and returning the distance to the closest one. See the `noise/voronoi.lisp` file.

### Failed Voronoi Experiments
I briefly tried to add weights to each of the voronoi feature points to try and make only some of the cells appear in the finished noise, and it didn't immediately work the way I wanted. I think I know why and could probably fix it, but I don't have the time right now.

I tried to get Chat to generate a version of voronoi where each cell contains a spiral pattern, but it seems to have locked up in the middle of generating that function. Interestingly, it thought that some of my prompts toward this goal were asking it to generate images.

## Curl Noise
Generates a vector field from a separate scalar noise where the vectors point perpendicular to the slopes of the original noise. The `curl-noise` function in `noise/warping.lisp` takes a scalar noise as input and outputs another scalar noise where the values are the magnitudes of the vectors in the vector field of the original noise. I think.

It looks really cool but not like good terrain by itself.

## Anisotropy
This might be the best thing I did. It's implemented in the `stretch` function of `noise/warping.lisp` and is fairly simple, just stretching and compressing one noise in accordance with another, but it adds really nice organic twists to otherwise sorta blocky noises.

## Warping in General
The idea is to slightly shift the coordinates you sample your noise at by an amount determined by another noise. I tried to use curl noise to determine the shift amount, which seems like the ideal use case for curl noise, but it didn't work well and I'm not sure why. Warping with other kinds of noise works, but only makes subtle changes. I think the anisotropy function would be better in most cases. See `warp` and `curl` in `noise/warping.lisp.`

## Spirals
I wanted a spiraly noise. Before Chat died trying to make spiral voronoi, I had it make a converter that just reads noise in polar coordinates instead of cartesian coordinates, making a pattern that spirals out from the center. I combined this with a function that transitioned from a spiral noise near the center to generic perlin noise further out to create a spiral in the middle of perlin hills.

## Spatial Diffusion
At least I think that's the right name. The basic idea is taking a geometric shape, like a circle or a rectangle or an amoeba, creating a gradient based on how far away you are from the boundary of the shape, and then blurring it with noise. I could see this being really useful for fixed-size maps, but I didn't think it would be easy to use to create an infinitely extensible map. If I spend more time on this, I may try to add an algorithm that scatters "structures" generated with spatial diffusion on top of another noise map. Why does that sound easier than building an entire map off of spatial diffusion?

## Noise Combinations
I wrote these functions by hand in `noise/noise-base.lisp`. There's a macro for creating multi-octave noise, an inversion function, a function to interpolate between two noises, and a post-processing function that I used for smoothing output.

# Part Two: Noise Continued

For this part, I made use of Deepseek through the OMP harness. Between prompts, I often manually edited the code, and sometimes it freaked out/overwrote my changes, which I'm not surprised about. I asked it to perform a range of task difficulties, and there was only one case where I'm confident doing it by hand would have been faster and better. I asked it to combine two systems and it took a very long time to produce the wrong result. However, its bad output helped me see how I actually wanted to organize the system, so I went in and made it work like I wanted.

One more thought I want to log for posterity: OMP suggests the next prompt you might want to give. Often, this prompt starts with praising the LLM. Why? Does the LLM respond to praise? Or is it just modeling itself off of human interactions where people are capable of doing praiseworthy work? What does it mean that the LLM encourages the user to praise it? Finally, can I tell it to stop doing that?

The final price of all this designing was $3.20.

## Spirals Again

Deepseek effortlessly constructed a spiraly noise based on voronoi. Now I can rest in peace.

## Voronoi with Varying Cell Sizes

The default voronoi noise has fairly uniform cell sizes. Deepseek produced one version composed of squares of differently-sized voronoi noises, then a second version where amorphous regions of varying cell sizes coexist near each other.

## Colors

Deepseek converted my color functions to use 24-bit RGB color instead of 8-bit RGB color, producing a smoother gradient. Then I/it wrote functions to apply those colors in smoothly combining regions.

## Varying Terrain Types

With the colored map in place, I wanted to be able to change the terrain characteristics within each color. After some trial and error, I/it got this to work. This is where the failed system merger I mentioned above came in---I was trying to get Deepseek to replace the original elevation calculations with the new, biome-dependent elevation functions.

## Stained Glass

Another thing I've wanted to do for a long time is procedurally generate stained-glass-like patterns. I looked online for some inspirational pictures and asked Deepseek what it thought. I had it generate regular grids of hexagons and triangles, which was kind of boring. Then I tried deforming those regular grids, but it still didn't look good.

I then decided to try to implement a particular motif that I saw repeated many times in my searching: a bunch of rectangles interspersed with circles. I started by having Deepseek generate a rectangular tiling using binary space partitioning, then had it implement the circles on top in another pass.

During this part of development, I experimented with interrupting Deepseek in the middle of its "thought" process and offering clarifications or corrections. It felt good, but I think it confused the model more than helped it.

Finally, we ended up with the pattern I wanted. Due to the limitations of ASCII pixel art, the circles are pretty blobby, but that's OK. There was a problem with the rectangle grid not changing with the seed, and Deepseek figured out that it was because the built-in sxhash function I was using to generate arbitrary numbers only processed the first few items in a list and ignored the rest. In the BSP case, the seed appeared as the last item in a long list and so wasn't being hashed with the rest of the values. On one hand, if I was writing the code, I wouldn't have tried to hash such a long list. On the other hand, if I were debugging this error myself, I probably would never have figured out that this was the problem.

Final thought on stained glass: the circles are placed using the same process as the voronoi feature points. This voronoi noise is really doing some heavy lifting.