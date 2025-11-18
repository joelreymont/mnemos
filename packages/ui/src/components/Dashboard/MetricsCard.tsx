import React from 'react';

interface MetricsCardProps {
  title: string;
  value: string | number;
  subtitle?: string;
  trend?: 'up' | 'down' | 'neutral';
  trendValue?: string;
  icon?: React.ReactNode;
}

export const MetricsCard: React.FC<MetricsCardProps> = ({
  title,
  value,
  subtitle,
  trend,
  trendValue,
  icon,
}) => {
  const getTrendColor = () => {
    switch (trend) {
      case 'up': return 'text-green-500';
      case 'down': return 'text-red-500';
      default: return 'text-gray-500';
    }
  };

  const getTrendIcon = () => {
    switch (trend) {
      case 'up': return '↑';
      case 'down': return '↓';
      default: return '→';
    }
  };

  return (
    <div className="bg-white dark:bg-gray-800 rounded-lg shadow-md p-6 hover:shadow-lg transition-shadow">
      <div className="flex items-center justify-between">
        <div className="flex-1">
          <div className="text-sm font-medium text-gray-500 dark:text-gray-400 uppercase tracking-wide">
            {title}
          </div>
          <div className="mt-2 flex items-baseline">
            <div className="text-3xl font-semibold text-gray-900 dark:text-white">
              {value}
            </div>
            {trendValue && (
              <div className={`ml-2 flex items-baseline text-sm font-semibold ${getTrendColor()}`}>
                <span>{getTrendIcon()}</span>
                <span className="ml-1">{trendValue}</span>
              </div>
            )}
          </div>
          {subtitle && (
            <div className="mt-1 text-sm text-gray-600 dark:text-gray-400">
              {subtitle}
            </div>
          )}
        </div>
        {icon && (
          <div className="flex-shrink-0 ml-4 text-gray-400 dark:text-gray-500">
            {icon}
          </div>
        )}
      </div>
    </div>
  );
};
