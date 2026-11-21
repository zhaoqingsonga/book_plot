// pm2 进程配置 - 田间记录本生成器（局域网共享）
// 启动：pm2 start /Users/m4/GitHub/book_plot/ecosystem.config.js
// 查看：pm2 status  /  日志：pm2 logs book-plot
// 停止：pm2 stop book-plot
//
// run.sh 末尾使用 exec 启动 Rscript，因此 pm2 跟踪到的是真正的 R 进程，
// max_memory_restart 才会生效。
module.exports = {
  apps: [
    {
      name: 'book-plot',
      script: '/Users/m4/GitHub/book_plot/run.sh',
      interpreter: '/bin/bash',
      cwd: '/Users/m4/GitHub/book_plot',
      exec_mode: 'fork',
      env: {
        PORT: '3681',
        LANG: 'zh_CN.UTF-8',
        TMPDIR: '/tmp'
      },
      max_memory_restart: '2G',
      kill_timeout: 5000,
      autorestart: true,
      watch: false,
      time: true,
      merge_logs: true
    }
  ]
};
