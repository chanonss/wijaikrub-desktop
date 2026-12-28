// Offer an explicit reload after a lost Shiny connection.
document.addEventListener('DOMContentLoaded', () => {
  const notice = document.createElement('div');
  notice.id = 'connection-notice'; notice.setAttribute('role', 'alert'); notice.hidden = true;
  const message = document.createElement('p');
  message.textContent = 'การเชื่อมต่อกับเซิร์ฟเวอร์ขาดหาย กรุณาเชื่อมต่อใหม่ อาจต้องนำเข้าข้อมูลและวิเคราะห์ใหม่';
  const retry = document.createElement('button'); retry.type = 'button';
  retry.textContent = 'เชื่อมต่อใหม่'; retry.addEventListener('click', () => location.reload());
  notice.append(message, retry); document.body.appendChild(notice);
  jQuery(document).on('shiny:disconnected', () => {
    notice.hidden = false; document.getElementById('app_shell')?.setAttribute('inert', '');
  });
  jQuery(document).on('shiny:connected', () => {
    notice.hidden = true; document.getElementById('app_shell')?.removeAttribute('inert');
  });
});
