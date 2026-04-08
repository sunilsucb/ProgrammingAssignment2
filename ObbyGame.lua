-- OBBY - 1000 Levels + Magic Carpet Shop
-- Place in ServerScriptService

local TOTAL_PLATFORMS = 1000
local START_HEIGHT = 5
local HEIGHT_INCREMENT = 10
local HORIZONTAL_SPREAD = 20
local PLATFORM_SIZE = Vector3.new(20, 2, 20)
local COLORS = {
    Color3.fromRGB(255, 100, 100),
    Color3.fromRGB(100, 200, 255),
    Color3.fromRGB(100, 255, 150),
    Color3.fromRGB(255, 220, 100),
    Color3.fromRGB(200, 100, 255),
    Color3.fromRGB(255, 150, 50),
}

local MarketplaceService = game:GetService("MarketplaceService")
local Players = game:GetService("Players")

-- ⚠️ IMPORTANT: Replace this with your REAL Gamepass ID from Roblox!
-- To get one: Go to your game on Roblox website -> Store -> Passes -> Create a Pass
-- Then copy the Pass ID number and paste it below.
local CARPET_GAMEPASS_ID = 000000 -- <<<< PUT YOUR REAL GAMEPASS ID HERE

local folder = Instance.new("Folder")
folder.Name = "ObbyPlatforms"
folder.Parent = workspace

-- Spawn platform
local spawnPad = Instance.new("Part")
spawnPad.Name = "SpawnPlatform"
spawnPad.Size = Vector3.new(30, 2, 30)
spawnPad.Position = Vector3.new(0, 0, 0)
spawnPad.Anchored = true
spawnPad.BrickColor = BrickColor.new("Bright green")
spawnPad.Material = Enum.Material.SmoothPlastic
spawnPad.Parent = folder

local spawnLabel = Instance.new("SurfaceGui", spawnPad)
spawnLabel.Face = Enum.NormalId.Top
local spawnText = Instance.new("TextLabel", spawnLabel)
spawnText.Size = UDim2.new(1, 0, 1, 0)
spawnText.BackgroundTransparency = 1
spawnText.Text = "START"
spawnText.TextColor3 = Color3.new(1, 1, 1)
spawnText.TextScaled = true
spawnText.Font = Enum.Font.GothamBold

local spawnLoc = workspace:FindFirstChild("SpawnLocation")
if spawnLoc then
    spawnLoc.Position = Vector3.new(0, 5, 0)
end

-- ============ SHOP ============

local shopFolder = Instance.new("Folder")
shopFolder.Name = "Shop"
shopFolder.Parent = workspace

-- Shop floor
local shopFloor = Instance.new("Part")
shopFloor.Size = Vector3.new(30, 1, 30)
shopFloor.Position = Vector3.new(60, 0, 0)
shopFloor.Anchored = true
shopFloor.BrickColor = BrickColor.new("Medium stone grey")
shopFloor.Material = Enum.Material.SmoothPlastic
shopFloor.Parent = shopFolder

-- Shop walls
local function makeWall(size, pos, color)
    local w = Instance.new("Part")
    w.Size = size
    w.Position = pos
    w.Anchored = true
    w.BrickColor = BrickColor.new(color)
    w.Material = Enum.Material.SmoothPlastic
    w.Parent = shopFolder
    return w
end

makeWall(Vector3.new(30, 15, 1), Vector3.new(60, 7.5, -15), "White")  -- back wall
makeWall(Vector3.new(1, 15, 30), Vector3.new(45, 7.5, 0), "White")    -- left wall
makeWall(Vector3.new(1, 15, 30), Vector3.new(75, 7.5, 0), "White")    -- right wall

-- Roof - made thicker (3 studs) and a distinct color so it's clearly visible
local roof = makeWall(Vector3.new(30, 3, 30), Vector3.new(60, 16, 0), "Medium stone grey")
roof.Material = Enum.Material.SmoothPlastic
roof.Name = "ShopRoof"

-- Shop sign
local signPart = makeWall(Vector3.new(20, 4, 1), Vector3.new(60, 13, 15), "Bright blue")
local signGui = Instance.new("SurfaceGui", signPart)
signGui.Face = Enum.NormalId.Front
local signLabel = Instance.new("TextLabel", signGui)
signLabel.Size = UDim2.new(1, 0, 1, 0)
signLabel.BackgroundTransparency = 1
signLabel.Text = "MAGIC CARPET SHOP"
signLabel.TextColor3 = Color3.new(1, 1, 1)
signLabel.TextScaled = true
signLabel.Font = Enum.Font.GothamBold

-- Rainbow Magic Carpet display
local carpetParts = {
    {Color3.fromRGB(255, 0, 0),     Vector3.new(0, 0, 0)},
    {Color3.fromRGB(255, 127, 0),   Vector3.new(2, 0, 0)},
    {Color3.fromRGB(255, 255, 0),   Vector3.new(4, 0, 0)},
    {Color3.fromRGB(0, 255, 0),     Vector3.new(6, 0, 0)},
    {Color3.fromRGB(0, 0, 255),     Vector3.new(8, 0, 0)},
    {Color3.fromRGB(148, 0, 211),   Vector3.new(10, 0, 0)},
}

local carpetBase = Vector3.new(54, 5, -5)

for _, data in ipairs(carpetParts) do
    local strip = Instance.new("Part")
    strip.Size = Vector3.new(2, 0.2, 6)
    strip.Position = carpetBase + data[2]
    strip.Anchored = true
    strip.Color = data[1]
    strip.Material = Enum.Material.Fabric
    strip.CastShadow = false
    strip.Parent = shopFolder
end

-- Carpet tassels (corners)
local tasselPositions = {
    Vector3.new(53, 4.5, -2), Vector3.new(53, 4.5, -8),
    Vector3.new(65, 4.5, -2), Vector3.new(65, 4.5, -8),
}
for _, pos in ipairs(tasselPositions) do
    local tassel = Instance.new("Part")
    tassel.Size = Vector3.new(0.5, 1, 0.5)
    tassel.Position = pos
    tassel.Anchored = true
    tassel.BrickColor = BrickColor.new("Bright green")
    tassel.Material = Enum.Material.SmoothPlastic
    tassel.Parent = shopFolder
end

-- Carpet label
local carpetLabelPart = Instance.new("Part")
carpetLabelPart.Size = Vector3.new(12, 4, 0.5)
carpetLabelPart.Position = Vector3.new(59, 3, -12)
carpetLabelPart.Anchored = true
carpetLabelPart.Transparency = 1
carpetLabelPart.Parent = shopFolder

local carpetGui = Instance.new("SurfaceGui", carpetLabelPart)
carpetGui.Face = Enum.NormalId.Front
local carpetLabel = Instance.new("TextLabel", carpetGui)
carpetLabel.Size = UDim2.new(1, 0, 1, 0)
carpetLabel.BackgroundTransparency = 1
carpetLabel.Text = "Rainbow Magic Carpet\n100 Robux\nWalk onto carpet to buy!"
carpetLabel.TextColor3 = Color3.new(1, 1, 0)
carpetLabel.TextScaled = true
carpetLabel.Font = Enum.Font.GothamBold

-- Buy trigger (touch the carpet to purchase)
local buyTrigger = Instance.new("Part")
buyTrigger.Size = Vector3.new(12, 1, 6)
buyTrigger.Position = Vector3.new(59, 4.8, -5)
buyTrigger.Anchored = true
buyTrigger.Transparency = 1
buyTrigger.CanCollide = false
buyTrigger.Parent = shopFolder

local debounce = {}

buyTrigger.Touched:Connect(function(hit)
    local player = Players:GetPlayerFromCharacter(hit.Parent)
    if not player then return end
    if debounce[player.UserId] then return end
    debounce[player.UserId] = true

    local hasPass = false
    local success, result = pcall(function()
        hasPass = MarketplaceService:UserOwnsGamePassAsync(player.UserId, CARPET_GAMEPASS_ID)
    end)

    if success and hasPass then
        -- Player already owns the carpet - give a chest reward
        local chest = Instance.new("Part")
        chest.Size = Vector3.new(4, 4, 4)
        chest.Position = player.Character.HumanoidRootPart.Position + Vector3.new(0, 2, 5)
        chest.Anchored = true
        chest.BrickColor = BrickColor.new("Bright yellow")
        chest.Material = Enum.Material.Neon
        chest.Parent = workspace

        local chestGui = Instance.new("SurfaceGui", chest)
        local chestLabel = Instance.new("TextLabel", chestGui)
        chestLabel.Size = UDim2.new(1, 0, 1, 0)
        chestLabel.BackgroundTransparency = 1
        chestLabel.Text = "CHEST!\nYou own the carpet!"
        chestLabel.TextColor3 = Color3.new(1, 1, 1)
        chestLabel.TextScaled = true
        chestLabel.Font = Enum.Font.GothamBold

        task.delay(5, function() chest:Destroy() end)
    else
        -- Player doesn't own it yet - prompt the Gamepass purchase
        -- This will show the Roblox purchase dialog that charges Robux
        MarketplaceService:PromptGamePassPurchase(player, CARPET_GAMEPASS_ID)
    end

    task.delay(3, function()
        debounce[player.UserId] = nil
    end)
end)

-- Listen for completed purchases so the carpet activates immediately after buying
MarketplaceService.PromptGamePassPurchaseFinished:Connect(function(player, gamePassId, wasPurchased)
    if gamePassId == CARPET_GAMEPASS_ID and wasPurchased then
        -- Player just bought the carpet! Give them a confirmation message.
        local sg = Instance.new("ScreenGui", player.PlayerGui)
        local label = Instance.new("TextLabel", sg)
        label.Size = UDim2.new(1, 0, 0.2, 0)
        label.Position = UDim2.new(0, 0, 0.4, 0)
        label.BackgroundColor3 = Color3.fromRGB(0, 0, 0)
        label.BackgroundTransparency = 0.3
        label.TextColor3 = Color3.fromRGB(100, 255, 100)
        label.Text = "Magic Carpet Purchased! Thank you!"
        label.TextScaled = true
        label.Font = Enum.Font.GothamBold
        task.delay(5, function() sg:Destroy() end)
    end
end)

-- ============ PLATFORMS ============

local prevX, prevZ = 0, 0
local BATCH_SIZE = 200

for batch = 1, TOTAL_PLATFORMS, BATCH_SIZE do
    local endIndex = math.min(batch + BATCH_SIZE - 1, TOTAL_PLATFORMS)
    for i = batch, endIndex do
        local height = START_HEIGHT + (i * HEIGHT_INCREMENT)
        local offsetX = prevX + math.random(-HORIZONTAL_SPREAD, HORIZONTAL_SPREAD)
        local offsetZ = prevZ + math.random(-HORIZONTAL_SPREAD, HORIZONTAL_SPREAD)

        offsetX = math.clamp(offsetX, -60, 60)
        offsetZ = math.clamp(offsetZ, -60, 60)
        prevX = offsetX
        prevZ = offsetZ

        local part = Instance.new("Part")
        part.Name = "Platform_" .. i
        part.Size = PLATFORM_SIZE
        part.Position = Vector3.new(offsetX, height, offsetZ)
        part.Anchored = true
        part.Material = Enum.Material.SmoothPlastic
        part.BrickColor = BrickColor.new(COLORS[i % #COLORS + 1])
        part.Parent = folder

        local gui = Instance.new("SurfaceGui", part)
        gui.Face = Enum.NormalId.Top
        local label = Instance.new("TextLabel", gui)
        label.Size = UDim2.new(1, 0, 1, 0)
        label.BackgroundTransparency = 1
        label.Text = "LVL " .. i
        label.TextColor3 = Color3.new(1, 1, 1)
        label.TextScaled = true
        label.Font = Enum.Font.GothamBold
    end
    task.wait()
    print("Generated up to level " .. endIndex)
end

-- WIN platform
local winPart = Instance.new("Part")
winPart.Name = "WinPlatform"
winPart.Size = Vector3.new(40, 2, 40)
winPart.Position = Vector3.new(prevX, START_HEIGHT + (TOTAL_PLATFORMS * HEIGHT_INCREMENT) + 10, prevZ)
winPart.Anchored = true
winPart.BrickColor = BrickColor.new("Bright yellow")
winPart.Material = Enum.Material.Neon
winPart.Parent = folder

local winGui = Instance.new("SurfaceGui", winPart)
winGui.Face = Enum.NormalId.Top
local winLabel = Instance.new("TextLabel", winGui)
winLabel.Size = UDim2.new(1, 0, 1, 0)
winLabel.BackgroundTransparency = 1
winLabel.Text = "YOU WIN!"
winLabel.TextColor3 = Color3.new(1, 1, 1)
winLabel.TextScaled = true
winLabel.Font = Enum.Font.GothamBold

winPart.Touched:Connect(function(hit)
    local player = Players:GetPlayerFromCharacter(hit.Parent)
    if player then
        local sg = Instance.new("ScreenGui", player.PlayerGui)
        local label = Instance.new("TextLabel", sg)
        label.Size = UDim2.new(1, 0, 1, 0)
        label.BackgroundColor3 = Color3.fromRGB(0, 0, 0)
        label.BackgroundTransparency = 0.3
        label.TextColor3 = Color3.fromRGB(255, 220, 0)
        label.Text = "YOU BEAT ALL 1000 LEVELS!"
        label.TextScaled = true
        label.Font = Enum.Font.GothamBold
        task.delay(5, function() sg:Destroy() end)
    end
end)

print("Obby + Shop generated!")
