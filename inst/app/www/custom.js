document.addEventListener('DOMContentLoaded', function() {
  // Handle user registration
  document.getElementById('registerBtn').addEventListener('click', function() {
    const username = document.getElementById('registerUsername').value;
    const password = document.getElementById('registerPassword').value;
    
    // Add AJAX call to register user
    // Example: $.post('/register', { username, password }, function(response) {
    //   alert(response.message);
    // });
  });

  // Handle user login
  document.getElementById('loginBtn').addEventListener('click', function() {
    const username = document.getElementById('loginUsername').value;
    const password = document.getElementById('loginPassword').value;
    
    // Add AJAX call to login user
    // Example: $.post('/login', { username, password }, function(response) {
    //   if (response.success) {
    //     window.location.href = '/dashboard';
    //   } else {
    //     alert(response.message);
    //   }
    // });
  });
});