import axios from 'axios';
import * as fs from 'fs';

interface PlotParameters {
  mean: number;
  sd: number;
}

async function fetchChartFromR(params: PlotParameters): Promise<Buffer> {
  const rServerUrl = `http://localhost:8000/plot`;
  
  try {
    const response = await axios.get(rServerUrl, {
      params: params,
      responseType: 'arraybuffer' // Crucial: tells axios to handle binary image data
    });
    
    return Buffer.from(response.data);
  } catch (error) {
    console.error("Failed to stream graphic from R server:", error);
    throw error;
  }
}

// Example usage: Fetch a chart and save it locally or stream it to a web browser
async function run() {
  const imageBuffer = await fetchChartFromR({ mean: 70000, sd: 10000 });
  fs.writeFileSync('dynamic_r_plot.png', imageBuffer);
  console.log("Successfully streamed image from R and saved to disk!");
}

run();