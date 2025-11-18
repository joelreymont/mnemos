import React from 'react';

interface DataPoint {
  label: string;
  value: number;
}

interface ChartCardProps {
  title: string;
  data: DataPoint[];
  type?: 'line' | 'bar';
  height?: number;
}

export const ChartCard: React.FC<ChartCardProps> = ({
  title,
  data,
  type = 'line',
  height = 200,
}) => {
  const maxValue = Math.max(...data.map(d => d.value), 1);
  const minValue = Math.min(...data.map(d => d.value), 0);
  const range = maxValue - minValue || 1;

  // Calculate SVG path for line chart
  const generateLinePath = () => {
    if (data.length === 0) return '';

    const width = 100;
    const stepX = width / (data.length - 1 || 1);

    const points = data.map((point, index) => {
      const x = index * stepX;
      const y = 100 - ((point.value - minValue) / range) * 90;
      return `${x},${y}`;
    });

    return `M ${points.join(' L ')}`;
  };

  // Generate bar heights
  const generateBars = () => {
    const barWidth = 80 / data.length;
    const gap = 20 / (data.length + 1);

    return data.map((point, index) => {
      const x = gap + index * (barWidth + gap);
      const heightPercent = ((point.value - minValue) / range) * 90;
      const y = 100 - heightPercent;

      return (
        <g key={index}>
          <rect
            x={`${x}%`}
            y={`${y}%`}
            width={`${barWidth}%`}
            height={`${heightPercent}%`}
            className="fill-blue-500 hover:fill-blue-600 transition-colors"
            rx="2"
          />
          <text
            x={`${x + barWidth / 2}%`}
            y="98%"
            textAnchor="middle"
            className="text-xs fill-gray-600 dark:fill-gray-400"
          >
            {point.label}
          </text>
        </g>
      );
    });
  };

  return (
    <div className="bg-white dark:bg-gray-800 rounded-lg shadow-md p-6">
      <h3 className="text-lg font-semibold text-gray-900 dark:text-white mb-4">
        {title}
      </h3>

      <div className="relative" style={{ height: `${height}px` }}>
        <svg
          className="w-full h-full"
          viewBox="0 0 100 100"
          preserveAspectRatio="none"
        >
          {/* Grid lines */}
          <line
            x1="0"
            y1="25"
            x2="100"
            y2="25"
            className="stroke-gray-200 dark:stroke-gray-700"
            strokeWidth="0.2"
          />
          <line
            x1="0"
            y1="50"
            x2="100"
            y2="50"
            className="stroke-gray-200 dark:stroke-gray-700"
            strokeWidth="0.2"
          />
          <line
            x1="0"
            y1="75"
            x2="100"
            y2="75"
            className="stroke-gray-200 dark:stroke-gray-700"
            strokeWidth="0.2"
          />

          {/* Chart */}
          {type === 'line' ? (
            <path
              d={generateLinePath()}
              fill="none"
              className="stroke-blue-500"
              strokeWidth="2"
              vectorEffect="non-scaling-stroke"
            />
          ) : (
            generateBars()
          )}

          {/* Data points for line chart */}
          {type === 'line' &&
            data.map((point, index) => {
              const x = (index / (data.length - 1 || 1)) * 100;
              const y = 100 - ((point.value - minValue) / range) * 90;
              return (
                <circle
                  key={index}
                  cx={`${x}%`}
                  cy={`${y}%`}
                  r="2"
                  className="fill-blue-500"
                />
              );
            })}
        </svg>
      </div>

      {/* Legend */}
      <div className="mt-4 flex justify-between text-xs text-gray-600 dark:text-gray-400">
        <span>Min: {minValue.toFixed(1)}</span>
        <span>Max: {maxValue.toFixed(1)}</span>
      </div>
    </div>
  );
};
