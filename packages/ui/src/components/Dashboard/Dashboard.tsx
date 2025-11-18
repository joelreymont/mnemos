import React, { useState, useEffect } from 'react';
import { MetricsCard } from './MetricsCard';
import { ChartCard } from './ChartCard';

interface ProjectMetrics {
  totalFiles: number;
  totalLines: number;
  totalSymbols: number;
  averageComplexity: number;
  qualityScore: number;
  testCoverage: number;
  languages: Record<string, number>;
}

interface PerformanceData {
  timestamp: string;
  responseTime: number;
  memoryUsage: number;
  activeConnections: number;
}

export const Dashboard: React.FC = () => {
  const [metrics, setMetrics] = useState<ProjectMetrics>({
    totalFiles: 0,
    totalLines: 0,
    totalSymbols: 0,
    averageComplexity: 0,
    qualityScore: 0,
    testCoverage: 0,
    languages: {},
  });

  const [performanceHistory, setPerformanceHistory] = useState<PerformanceData[]>([]);
  const [loading, setLoading] = useState(true);

  // Fetch metrics from backend
  useEffect(() => {
    const fetchMetrics = async () => {
      try {
        // In production, fetch from real API
        // const response = await fetch('/api/metrics');
        // const data = await response.json();

        // Mock data for demonstration
        setMetrics({
          totalFiles: 342,
          totalLines: 45823,
          totalSymbols: 1247,
          averageComplexity: 8.3,
          qualityScore: 87,
          testCoverage: 76,
          languages: {
            'Common Lisp': 18450,
            'TypeScript': 15320,
            'JavaScript': 8940,
            'Python': 2113,
          },
        });

        // Mock performance history
        setPerformanceHistory([
          { timestamp: '10:00', responseTime: 45, memoryUsage: 234, activeConnections: 12 },
          { timestamp: '10:15', responseTime: 52, memoryUsage: 245, activeConnections: 15 },
          { timestamp: '10:30', responseTime: 48, memoryUsage: 241, activeConnections: 14 },
          { timestamp: '10:45', responseTime: 43, memoryUsage: 238, activeConnections: 13 },
          { timestamp: '11:00', responseTime: 50, memoryUsage: 248, activeConnections: 16 },
          { timestamp: '11:15', responseTime: 46, memoryUsage: 242, activeConnections: 14 },
        ]);

        setLoading(false);
      } catch (error) {
        console.error('Failed to fetch metrics:', error);
        setLoading(false);
      }
    };

    fetchMetrics();

    // Refresh metrics every 30 seconds
    const interval = setInterval(fetchMetrics, 30000);
    return () => clearInterval(interval);
  }, []);

  if (loading) {
    return (
      <div className="flex items-center justify-center h-screen">
        <div className="text-lg text-gray-600 dark:text-gray-400">
          Loading metrics...
        </div>
      </div>
    );
  }

  const languageData = Object.entries(metrics.languages).map(([label, value]) => ({
    label,
    value,
  }));

  const responseTimeData = performanceHistory.map(p => ({
    label: p.timestamp,
    value: p.responseTime,
  }));

  const memoryData = performanceHistory.map(p => ({
    label: p.timestamp,
    value: p.memoryUsage,
  }));

  return (
    <div className="min-h-screen bg-gray-50 dark:bg-gray-900 p-6">
      <div className="max-w-7xl mx-auto">
        {/* Header */}
        <div className="mb-8">
          <h1 className="text-3xl font-bold text-gray-900 dark:text-white">
            Performance Dashboard
          </h1>
          <p className="mt-2 text-gray-600 dark:text-gray-400">
            Real-time project metrics and system performance
          </p>
        </div>

        {/* Metrics Grid */}
        <div className="grid grid-cols-1 md:grid-cols-2 lg:grid-cols-4 gap-6 mb-8">
          <MetricsCard
            title="Total Files"
            value={metrics.totalFiles.toLocaleString()}
            subtitle="Analyzed files"
            trend="up"
            trendValue="+12"
          />
          <MetricsCard
            title="Lines of Code"
            value={metrics.totalLines.toLocaleString()}
            subtitle="Across all languages"
            trend="up"
            trendValue="+2.3k"
          />
          <MetricsCard
            title="Symbols"
            value={metrics.totalSymbols.toLocaleString()}
            subtitle="Functions, classes, etc."
            trend="neutral"
            trendValue="+45"
          />
          <MetricsCard
            title="Quality Score"
            value={`${metrics.qualityScore}%`}
            subtitle="Overall code quality"
            trend="up"
            trendValue="+3%"
          />
        </div>

        {/* Secondary Metrics */}
        <div className="grid grid-cols-1 md:grid-cols-3 gap-6 mb-8">
          <MetricsCard
            title="Avg Complexity"
            value={metrics.averageComplexity.toFixed(1)}
            subtitle="Cyclomatic complexity"
            trend="down"
            trendValue="-0.5"
          />
          <MetricsCard
            title="Test Coverage"
            value={`${metrics.testCoverage}%`}
            subtitle="Code covered by tests"
            trend="up"
            trendValue="+4%"
          />
          <MetricsCard
            title="Active Sessions"
            value={performanceHistory[performanceHistory.length - 1]?.activeConnections || 0}
            subtitle="Current connections"
            trend="neutral"
            trendValue="±2"
          />
        </div>

        {/* Charts */}
        <div className="grid grid-cols-1 lg:grid-cols-2 gap-6 mb-8">
          <ChartCard
            title="Response Time (ms)"
            data={responseTimeData}
            type="line"
            height={250}
          />
          <ChartCard
            title="Memory Usage (MB)"
            data={memoryData}
            type="line"
            height={250}
          />
        </div>

        {/* Language Distribution */}
        <div className="grid grid-cols-1 gap-6">
          <ChartCard
            title="Lines by Language"
            data={languageData}
            type="bar"
            height={300}
          />
        </div>

        {/* Recent Activity */}
        <div className="mt-8 bg-white dark:bg-gray-800 rounded-lg shadow-md p-6">
          <h3 className="text-lg font-semibold text-gray-900 dark:text-white mb-4">
            Recent Activity
          </h3>
          <div className="space-y-3">
            <ActivityItem
              timestamp="2 minutes ago"
              message="Analyzed 15 files in packages/backend/src/parser"
              type="success"
            />
            <ActivityItem
              timestamp="5 minutes ago"
              message="Generated quality report with score: 87/100"
              type="info"
            />
            <ActivityItem
              timestamp="10 minutes ago"
              message="Detected circular dependency in module graph"
              type="warning"
            />
            <ActivityItem
              timestamp="15 minutes ago"
              message="Completed full project analysis (342 files)"
              type="success"
            />
          </div>
        </div>
      </div>
    </div>
  );
};

interface ActivityItemProps {
  timestamp: string;
  message: string;
  type: 'success' | 'warning' | 'error' | 'info';
}

const ActivityItem: React.FC<ActivityItemProps> = ({ timestamp, message, type }) => {
  const getTypeColor = () => {
    switch (type) {
      case 'success': return 'bg-green-100 text-green-800 dark:bg-green-900 dark:text-green-200';
      case 'warning': return 'bg-yellow-100 text-yellow-800 dark:bg-yellow-900 dark:text-yellow-200';
      case 'error': return 'bg-red-100 text-red-800 dark:bg-red-900 dark:text-red-200';
      default: return 'bg-blue-100 text-blue-800 dark:bg-blue-900 dark:text-blue-200';
    }
  };

  const getTypeIcon = () => {
    switch (type) {
      case 'success': return '✓';
      case 'warning': return '⚠';
      case 'error': return '✗';
      default: return 'ℹ';
    }
  };

  return (
    <div className="flex items-start space-x-3">
      <div className={`flex-shrink-0 w-6 h-6 rounded-full flex items-center justify-center text-sm ${getTypeColor()}`}>
        {getTypeIcon()}
      </div>
      <div className="flex-1 min-w-0">
        <p className="text-sm text-gray-900 dark:text-white">{message}</p>
        <p className="text-xs text-gray-500 dark:text-gray-400 mt-1">{timestamp}</p>
      </div>
    </div>
  );
};
