# Bu faylın mövcudluğu Shiny-nin R/ qovluğundakı faylları AVTOMATİK
# source() etməsini söndürür (Shiny >= 1.5 davranışı).
#
# Niyə lazımdır? app.R modulları özü, lazım olan ardıcıllıqla yükləyir.
# Avtomatik yükləmə aktiv olsaydı, bu qovluqdakı hər fayl dashboard hər
# açılanda yenidən icra olunardı — o cümlədən ağır hesablama skriptləri.
