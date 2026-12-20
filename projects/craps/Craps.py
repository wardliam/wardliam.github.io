import sys
import pygame
import random
from pathlib import Path


# -----------------------------
# CHIP CLASS
# -----------------------------
class Chip:
    def __init__(self, x: int, y: int, radius: int, value: int, color: str):
        # Store the chip's location, size, dollar value, and color
        self.x = x
        self.y = y
        self.radius = radius
        self.value = value
        self.color = color
        self.selected = False

    def draw(self, screen):
        # Draw a filled circle representing the chip
        pygame.draw.circle(
            screen, self.color,
            (self.x, self.y), self.radius
        )

        # Draw a white outline around the chip
        # The final argument (3) is the border thickness
        if not self.selected:
            pygame.draw.circle(
                screen, "white",
                (self.x, self.y), self.radius, 3
            )
        else:
            pygame.draw.circle(
                screen, "yellow",
                (self.x, self.y), self.radius, 3
            )
        # Create text showing the chip's dollar value
        font = pygame.font.Font(None, 20)
        if not self.selected:
            text = font.render(
                f"${self.value}", True, "white"
            )
        else:
            text = font.render(
                f"${self.value}", True, "yellow"
            )

        # Center the text inside the chip
        text_rect = text.get_rect(
            center=(self.x, self.y)
        )
        screen.blit(text, text_rect)

    def is_clicked(self, mouse_pos):
        # Calculate distance between mouse click and chip center
        # If distance is less than radius, the click is inside the chip
        distance = (
            (mouse_pos[0] - self.x) ** 2
            + (mouse_pos[1] - self.y) ** 2
        ) ** 0.5

        return distance <= self.radius


# -----------------------------
# BET AREA CLASS
# -----------------------------
class BetArea:
    def __init__(self, name, rect):
        # Name identifies the type of bet
        self.name = name

        # pygame.Rect creates a rectangular clickable region
        self.rect = pygame.Rect(rect)

    def is_clicked(self, mouse_pos):
        # Returns True if the mouse is inside the rectangle
        return self.rect.collidepoint(mouse_pos)

    def draw_outline(self, screen):
        # Used to show betting-area boundaries while debugging
        pygame.draw.rect(screen, "red", self.rect, 2)


# -----------------------------
# MAIN GAME CLASS
# -----------------------------
class Craps_Game:

    def __init__(self):
        # Initialize Pygame
        pygame.init()
        clock = pygame.time.Clock()

        self.roll=0
        self.come=None  # FIXED: No Come point has been established yet
        self.point=None
        self.oldbankroll=0
        self.lastpayout=0
        self.show_buy_in=True
        self.show_rebuy=False
        self.buy_in_text=''


        # Create the game window and set its title
        self.screen = pygame.display.set_mode(
            (1200, 800),
            pygame.SCALED | pygame.RESIZABLE
)
        self.dim_surface=pygame.Surface(self.screen.get_size(),pygame.SRCALPHA)
        self.dim_surface.fill((0,0,0,225))

        pygame.display.set_caption("Craps Simulator")

        BASE_DIR = Path(__file__).resolve().parent

        # Load the craps table image from the project folder
        self.background = pygame.image.load(
            str(BASE_DIR / "graphics" / "craps table.png")
        )

        # Resize the image to fit the game window
        self.background = pygame.transform.scale(
            self.background,
            self.screen.get_size()
        )

        # Player starts with $10,000
        self.bankroll = 0

        # Create the four chips players can select
        # Arguments: x, y, radius, value, color
        self.chips = [
            Chip(35, 770, 22, 5, "red"),
            Chip(90, 770, 22, 10, "blue"),
            Chip(145, 770, 22, 25, "green"),
            Chip(200, 770, 22, 100, "black")
        ]

        # Rectangle representing the RESET button
        # Arguments: x, y, width, height
        self.reset_button = pygame.Rect(35, 695, 165, 45)

        # No chip is selected when the game first starts
        self.selected_chip = None

        self.dice_images = []
        self.dice_rolling_images = []

        # Load dice images
        for num in range(1, 7):
            dice_image = pygame.image.load(
                str(BASE_DIR / "graphics" / "dice" / f"{num}.png")
            )
            self.dice_images.append(dice_image)

        # Load rolling animation images
        for num in range(1, 9):
            dice_rolling_image = pygame.image.load(
                str(BASE_DIR / "graphics" / "animation" / f"roll{num}.png")
            )
            self.dice_rolling_images.append(dice_rolling_image)

        self.is_rolling = False
        self.rolling_images_counter = 0
        self.dice_num_image_1 = self.dice_images[0]
        self.dice_num_image_2 = self.dice_images[0]
        self.first = True


        # Dictionary stores all bets currently on the table
        # Each bet will contain a list of chips and a position
        self.bets = {}

        # Converts coordinates from the original image (824x582)
        # to the game window size (1200x800)
        def scaled_rect(x, y, width, height):
            sx = 1200 / 824
            sy = 800 / 582

            return (
                round(x * sx),
                round(y * sy),
                round(width * sx),
                round(height * sy)
            )

        # -----------------------------
        # REGULAR BETTING AREAS
        # -----------------------------
        # Each BetArea has a name and a clickable rectangle
        # Two areas can share a name and count as the same bet
        self.bet_areas = [

            # PASS LINE: bottom and left-side buttons
            BetArea("Pass Line",
                    scaled_rect(270, 492, 200, 48)),
            BetArea("Pass Line",
                    scaled_rect(140, 165, 43, 345)),

            # DON'T PASS: bottom and left-side buttons
            BetArea("Don't Pass",
                    scaled_rect(280, 440, 190, 42)),
            BetArea("Don't Pass",
                    scaled_rect(190, 145, 50, 245)),

            # COME AND FIELD
            BetArea("Come",
                    scaled_rect(255, 245, 215, 45)),
            BetArea("Field",
                    scaled_rect(280, 350, 185, 75)),

            # NUMBER BETS
            BetArea("4", scaled_rect(500, 165, 36, 69)),
            BetArea("5", scaled_rect(458, 165, 36, 69)),
            BetArea("6", scaled_rect(416, 165, 36, 69)),
            BetArea("8", scaled_rect(375, 165, 36, 69)),
            BetArea("9", scaled_rect(334, 165, 36, 69)),
            BetArea("10", scaled_rect(294, 165, 36, 69)),

            # SEVEN
            BetArea("Seven",
                    scaled_rect(499, 264, 213, 46)),

            # HARDWAYS
            BetArea("Hard 6",
                    scaled_rect(499, 313, 104, 43)),
            BetArea("Hard 10",
                    scaled_rect(606, 313, 105, 43)),
            BetArea("Hard 8",
                    scaled_rect(499, 360, 104, 43)),
            BetArea("Hard 4",
                    scaled_rect(606, 360, 105, 43)),

            # PROPOSITION BETS
            BetArea("2+2 (15 for 1)",
                    scaled_rect(499, 408, 70, 41)),
            BetArea("Aces",
                    scaled_rect(573, 408, 62, 41)),
            BetArea("Boxcars",
                    scaled_rect(639, 408, 72, 41)),
            BetArea("Ace Deuce",
                    scaled_rect(499, 453, 104, 43)),
            BetArea("Yo Eleven",
                    scaled_rect(606, 453, 105, 43)),

            # CRAPS
            BetArea("Craps",
                    scaled_rect(499, 501, 213, 45))
        ]

        # -----------------------------
        # FIXED LINE BET POSITIONS
        # -----------------------------
        # Regardless of whether the player clicks the side or bottom
        # Pass Line / Don't Pass, chips appear at the bottom location
        self.line_positions = {
            "Pass Line": scaled_rect(270, 492, 200, 48),
            "Don't Pass": scaled_rect(280, 440, 190, 42)
        }

        
        # Separate buttons for placing odds behind the line bets
        self.odds_areas = [
            BetArea("Pass Line Odds",
                    scaled_rect(310, 542, 120, 23)),
            BetArea("Don't Pass Odds",
                    scaled_rect(310, 484, 120, 23))
        ]

        # Hide the red outlines around betting regions
        self.show_hitboxes = False

        # Clock controls how many times the game loop runs per second
        self.clock = pygame.time.Clock()

    # -----------------------------
    # PLACE BET METHOD
    # -----------------------------
    def place_bet(self, area):
        # Stop if the player has not selected a chip
        if self.selected_chip is None:
            return

        # Stop if the selected chip costs more than the bankroll
        if self.bankroll < self.selected_chip.value:
            print("Not enough money!")
            return

        # If this betting area has no chips yet, create its entry
        if area.name not in self.bets:

            # Pass Line and Don't Pass use their fixed bottom positions
            if area.name in self.line_positions:
                position = pygame.Rect(
                    self.line_positions[area.name]
                ).center
            else:
                # All other bets use the center of their clicked area
                position = area.rect.center

            # Store the bet's chip list and drawing position
            self.bets[area.name] = {
                "chips": [],
                "position": position
            }

        # Add the selected chip's information to the bet's stack
        self.bets[area.name]["chips"].append({
            "value": self.selected_chip.value,
            "color": self.selected_chip.color
        })

        # Subtract the chip value from the player's bankroll
        self.bankroll -= self.selected_chip.value

        # Add together the values of every chip on this bet
        total = sum(
            chip["value"]
            for chip in self.bets[area.name]["chips"]
        )

        # Display the bet and updated bankroll in the terminal
        print(
            f"${self.selected_chip.value} placed on {area.name}. "
            f"Total: ${total}. Bankroll: ${self.bankroll:,}"
        )

    # -----------------------------
    # RESET BETS METHOD
    # -----------------------------
    def reset_bets(self):
        # Go through every betting area currently holding chips
        bets=self.bets.copy()
        unremovable=['Pass Line','Pass Line Odds', 'Come', "Don't Pass","Don't Pass Odds"]

        for key, value in bets.items():
            if key in unremovable: 
                continue
            else:
                for chip in value['chips']:
                    self.bankroll += chip["value"]
                del self.bets[key]
                

        print(f"All bets reset! Bankroll: ${self.bankroll:,}")

    # -----------------------------
    # DRAW ODDS BUTTON METHOD
    # -----------------------------
    def draw_odds_button(self, area):
        # Draw a blue rectangle for the odds button
        pygame.draw.rect(
            self.screen,
            (35, 75, 145),
            area.rect,
            border_radius=5
        )

        # Add a white border around the button
        pygame.draw.rect(
            self.screen,
            "white",
            area.rect,
            2,
            border_radius=5
        )

        font = pygame.font.Font(None, 19)

        # Choose button text based on which odds area it represents
        label = (
            "PASS ODDS"
            if area.name == "Pass Line Odds"
            else "DON'T PASS ODDS"
        )

        # Center the label inside the odds button
        text = font.render(label, True, "white")
        text_rect = text.get_rect(center=area.rect.center)
        self.screen.blit(text, text_rect)

    # -----------------------------
    # DRAW BETS METHOD
    # -----------------------------
    def draw_bets(self):
        # Loop through each bet and its stored information
        for area_name, bet_data in self.bets.items():

            # Get the center position and list of chips
            center_x, center_y = bet_data["position"]
            stack = bet_data["chips"]

            # Draw every chip in the stack
            for index, chip_data in enumerate(stack):

                # Move each additional chip upward by 6 pixels
                offset = index * 6

                # Create a temporary Chip object to draw on screen
                placed_chip = Chip(
                    center_x,
                    center_y - offset,
                    22,
                    chip_data["value"],
                    chip_data["color"]
                )

                placed_chip.draw(self.screen)

            # Calculate the total amount wagered on this area
            total = sum(chip["value"] for chip in stack)

            # Display the total next to the chip stack
            font = pygame.font.Font(None, 24)
            total_text = font.render(
                f"${total}", True, "yellow"
            )

            self.screen.blit(
                total_text,
                (center_x + 25, center_y + 15)
            )

    # -----------------------------
    # MAIN GAME LOOP
    # -----------------------------
    def run_game(self):

        # Runs continuously until the player closes the window
        while True:
            
            # Process all events since the previous frame
            for event in pygame.event.get():
                if self.show_buy_in==True and event.type == pygame.KEYDOWN:
                    if event.unicode.isdigit() ==True:
                        self.buy_in_text+=event.unicode
                    elif event.key ==pygame.K_BACKSPACE:
                        self.buy_in_text=self.buy_in_text[:-1]
                    elif event.key ==pygame.K_RETURN and len(self.buy_in_text)>0:
                        self.bankroll=int(self.buy_in_text)
                        self.show_buy_in=False
                        self.buy_in_text=''

                if self.show_rebuy==True and event.type == pygame.KEYDOWN:
                    if event.unicode.isdigit() ==True:
                        self.buy_in_text+=event.unicode
                    elif event.key ==pygame.K_BACKSPACE:
                        self.buy_in_text=self.buy_in_text[:-1]
                    elif event.key ==pygame.K_RETURN and len(self.buy_in_text)>0:
                        self.bankroll+=int(self.buy_in_text)
                        self.show_rebuy=False
                        self.buy_in_text=''

            

                # Close the program if the window's X is clicked
                if event.type == pygame.QUIT:
                    pygame.quit()
                    sys.exit()

                # Only respond to left mouse clicks
                if (
                    event.type == pygame.MOUSEBUTTONDOWN
                    and event.button == 1
                ):

                    # Get the coordinates where the player clicked
                    mouse_pos = event.pos

                    # -----------------------------
                    # RESET BUTTON
                    # -----------------------------
                    if self.reset_button.collidepoint(mouse_pos):
                        self.reset_bets()

                        # Skip the remaining checks for this click
                        continue

                    # -----------------------------
                    # SELECT CHIP
                    # -----------------------------
                    chip_clicked = False

                    # Check whether the player clicked a chip button
                    for chip in self.chips:
                        if chip.is_clicked(mouse_pos):

                            # Save this chip as the selected denomination
                            self.selected_chip = chip
                            chip_clicked = True

                            print(f"Selected ${chip.value} chip")
                            chip.selected = True
                            break

                    # Don't place a bet on the same click used to select
                    if chip_clicked:
                        continue

                    # Cannot place a bet until a chip is selected
                    if self.selected_chip is None:
                        continue

                    # -----------------------------
                    # CHECK ODDS BUTTONS FIRST
                    # -----------------------------
                    odds_clicked = False

                    for area in self.odds_areas:

                        # Determine which original line bet is required
                        required_bet = (
                            "Pass Line"
                            if area.name == "Pass Line Odds"
                            else "Don't Pass"
                        )

                        # Odds can only be placed after the line bet exists
                        if required_bet in self.bets:
                            if self.point ==None:
                                continue

                            # Check whether the odds button was clicked
                            if area.is_clicked(mouse_pos):
                                self.place_bet(area)
                                odds_clicked = True
                                break

                    # Prevent an odds click from placing a regular bet
                    if odds_clicked:
                        continue

                    # -----------------------------
                    # CHECK REGULAR BETS
                    # -----------------------------
                    for area in self.bet_areas:

                        # Find which betting region was clicked
                        
                        if area.is_clicked(mouse_pos):
                            self.place_bet(area)

                            # Only place one bet per click
                            break

                         
            # -----------------------------
            # DRAW EVERYTHING
            # -----------------------------

            # Redraw the background every frame
            self.screen.blit(self.background, (0, 0))

            # Optionally draw red betting outlines for debugging
            if self.show_hitboxes:
                for area in self.bet_areas + self.odds_areas:
                    pygame.draw.rect(
                        self.screen, "red", area.rect, 2
                    )

            # -----------------------------
            # DRAW ODDS BUTTONS
            # -----------------------------
            for area in self.odds_areas:

                # Find the line bet needed to unlock this odds button
                required_bet = (
                    "Pass Line"
                    if area.name == "Pass Line Odds"
                    else "Don't Pass"
                )

                # Only display the button if its line bet exists
                if required_bet in self.bets and (self.point!=None):
                    self.draw_odds_button(area)

            # -----------------------------
            # DRAW BANKROLL
            # -----------------------------
            bankroll_font = pygame.font.Font(None, 40)

            # Create text with comma formatting (e.g., $10,000)
            bankroll_text = bankroll_font.render(
                f"Bankroll: ${round(self.bankroll,2):,}",
                True, (197, 164, 94)
            )

            # Position the text at the top-right of the window
            bankroll_rect = bankroll_text.get_rect(
                midtop=(600, 75)
            )

            # Make a black rectangle slightly larger than the text
            background_rect = bankroll_rect.inflate(20, 15)

            pygame.draw.rect(
                self.screen,
                "black",
                background_rect,
                border_radius=8
            )
            pygame.draw.rect(
                    self.screen,
                    (197, 164, 94),
                    background_rect,width=3,
                    border_radius=12
                )

            # Draw bankroll text over the black background
            self.screen.blit(bankroll_text, bankroll_rect)


            # -----------------------------
            # DRAW POINT
            # -----------------------------
            point_font = pygame.font.Font(None, 40)

            # Create text with point
            point_text = point_font.render(
                f"Point: {self.point}",
                True, (197, 164, 94)
            )

            # Position the text at the top-right of the window
            point_rect = point_text.get_rect(
                midtop=(600, 25)
            )

            # Make a black rectangle slightly larger than the text
            pointbackground_rect = point_rect.inflate(20, 15)

            pygame.draw.rect(
                self.screen,
                "black",
                pointbackground_rect,
                border_radius=8
            )
            pygame.draw.rect(
                    self.screen,
                    (197, 164, 94),
                    pointbackground_rect,width=3,
                    border_radius=12
                )

            # Draw bankroll text over the black background
            self.screen.blit(point_text, point_rect)

            
# -----------------------------
            # DRAW Payout
            # -----------------------------
            payout_font = pygame.font.Font(None, 40)

            # Create text with point
            payout_text = point_font.render(
                f"Last Payout: {round(self.lastpayout,2)}",
                True, (197, 164, 94)
            )

            # Position the text at the top-right of the window
            payout_rect = payout_text.get_rect(
                topright=(1170, 25)
            )

            # Make a black rectangle slightly larger than the text
            layoutbackground_rect = payout_rect.inflate(20, 15)

            pygame.draw.rect(
                self.screen,
                "black",
                layoutbackground_rect,
                border_radius=8
            )

            pygame.draw.rect(
                    self.screen,
                    (197, 164, 94),
                    layoutbackground_rect,width=3,
                    border_radius=12
                )

            # Draw bankroll text over the black background
            self.screen.blit(payout_text, payout_rect)


            # -----------------------------
            # DRAW RESET BUTTON
            # -----------------------------
            pygame.draw.rect(
                self.screen,
                "darkred",
                self.reset_button,
                border_radius=8
            )




            # White border around RESET
            pygame.draw.rect(
                self.screen,
                (197, 164, 94),
                self.reset_button,
                2,
                border_radius=8
            )

            # Create and center the RESET label
            font = pygame.font.Font(None, 32)
            reset_text = font.render("RESET", True, (197, 164, 94))
            reset_rect = reset_text.get_rect(
                center=self.reset_button.center
            )

            self.screen.blit(reset_text, reset_rect)

            # -----------------------------
            # DRAW CHIP SELECTION BUTTONS
            # -----------------------------
            for chip in self.chips:
                if self.selected_chip != chip:
                    chip.selected = False
                chip.draw(self.screen)

            # Draw every placed bet, including stacked chips
            self.draw_bets()

            key = pygame.key.get_pressed()
                                    
            if key[pygame.K_SPACE] and self.is_rolling is False:
                self.is_rolling = True
        
                rand_num_1 = random.randint(0, 5)
                self.dice_num_image_1 = self.dice_images[rand_num_1]
                rand_num_2 = random.randint(0, 5)
                self.dice_num_image_2 = self.dice_images[rand_num_2]
                
                self.screen.blit(
                    self.dice_rolling_images[self.rolling_images_counter],
                    (850, 200)
                )
                self.screen.blit(
                    self.dice_rolling_images[self.rolling_images_counter],
                    (1050, 200)
                )

                self.rolling_images_counter += 1
                self.first = True

                self.roll=rand_num_1+1+rand_num_2+1
                
                
            
            elif self.is_rolling and key[pygame.K_SPACE]:
                    # Show rolling animation
                self.screen.blit(
                    self.dice_rolling_images[self.rolling_images_counter],
                    (850, 200)
                )
                self.screen.blit(
                    self.dice_rolling_images[self.rolling_images_counter],
                    (1050, 200)
                )
                self.rolling_images_counter += 1
        
                if self.rolling_images_counter >= 8:
                            
                    self.rolling_images_counter = 0

            elif self.is_rolling and not key[pygame.K_SPACE]:
                self.is_rolling =False
                self.oldbankroll=self.bankroll
                self.process_roll(rand_num_1,rand_num_2)
                self.lastpayout=self.bankroll-self.oldbankroll
                self.rolling_images_counter = 0
                            
        
            else:
                        # Show final dice
                self.screen.blit(self.dice_num_image_1, (850, 200))
                self.screen.blit(self.dice_num_image_2, (1050, 200))
                if self.first:
                    self.first = False   

            # Update the display with everything drawn this frame
            

            if self.show_buy_in==True:

                self.screen.blit(self.dim_surface,(0,0))
                
                buy_font = pygame.font.Font(None, 40)
                question_font = pygame.font.Font(None, 26)

                # Create text with point
                buy_text = buy_font.render(
                    f"Welcome to Craps!",
                    True, (197, 164, 94))
                question_text=question_font.render(f"How much are you buying in for?",True,"white")

                # Position the text at the top-right of the window
                buy_rect = buy_text.get_rect(
                    center=(600, 325)
                )
                question_rect = question_text.get_rect(
                    center=(600, 370)
                )

                # Make a black rectangle slightly larger than the text
                buybackground_rect = pygame.Rect(400, 290, 400, 200)

                

                pygame.draw.rect(
                    self.screen,
                    "black",
                    buybackground_rect,
                    border_radius=12
                )

                pygame.draw.rect(
                    self.screen,
                    (197, 164, 94),
                    buybackground_rect,width=3,
                    border_radius=12
                )


                input_rect=pygame.Rect(500, 400, 200, 35)
                pygame.draw.rect(self.screen,(23, 35, 51), input_rect,border_radius=8)
                input_text=buy_font.render('$'+self.buy_in_text,True,(197, 164, 94))
                self.screen.blit(input_text,input_rect)

    
                confirm_text=question_font.render('Press Enter to Confirm',True,(160, 170, 184))
                confirm_rect = confirm_text.get_rect(
                    center=(600, 460)
                )
                self.screen.blit(confirm_text,confirm_rect)



                # Draw bankroll text over the black background
                self.screen.blit(buy_text, buy_rect)
                self.screen.blit(question_text, question_rect)

            if self.bankroll<5 and len(self.bets)==0 and self.show_buy_in==False:
                self.screen.blit(self.dim_surface,(0,0))
                self.show_rebuy=True

                buy_font = pygame.font.Font(None, 40)
                question_font = pygame.font.Font(None, 26)

                # Create text with point
                buy_text = buy_font.render(
                    f"No More Money!",
                    True, (197, 164, 94))
                question_text=question_font.render(f"How much are you buying back in for?",True,"white")

                # Position the text at the top-right of the window
                buy_rect = buy_text.get_rect(
                    center=(600, 325)
                )
                question_rect = question_text.get_rect(
                    center=(600, 370)
                )

                # Make a black rectangle slightly larger than the text
                buybackground_rect = pygame.Rect(400, 290, 400, 200)

                

                pygame.draw.rect(
                    self.screen,
                    "black",
                    buybackground_rect,
                    border_radius=12
                )

                pygame.draw.rect(
                    self.screen,
                    (197, 164, 94),
                    buybackground_rect,width=3,
                    border_radius=12
                )


                input_rect=pygame.Rect(500, 400, 200, 35)
                pygame.draw.rect(self.screen,(23, 35, 51), input_rect,border_radius=8)
                input_text=buy_font.render('$'+self.buy_in_text,True,(197, 164, 94))
                self.screen.blit(input_text,input_rect)

    
                confirm_text=question_font.render('Press Enter to Confirm',True,(160, 170, 184))
                confirm_rect = confirm_text.get_rect(
                    center=(600, 460)
                )
                self.screen.blit(confirm_text,confirm_rect)



                # Draw bankroll text over the black background
                self.screen.blit(buy_text, buy_rect)
                self.screen.blit(question_text, question_rect)

            
                
            pygame.display.flip()
            # Limit the loop to 60 frames per second
            self.clock.tick(60)

    

    def process_roll(self, die1, die2):

        # CHANGED: Remember the point at the START of the roll.
        # This lets us distinguish a come-out roll from a point-phase roll.
        old_point = self.point

        # CHANGED: Check bets before updating the point.
        # Otherwise, establishing a point of 6 would immediately
        # count as hitting that point.
        self.check_bets(die1, die2)

        # CHANGED: Removed duplicate Come logic.
        # Come bets are already handled in check_bets().

        # COME-OUT ROLL
        if old_point is None:

            craps_and_naturals = [2, 3, 7, 11, 12]

            if self.roll not in craps_and_naturals:
                self.point = self.roll

            # CHANGED: Removed Pass Line payouts from here.
            # All bet payouts should be handled in check_bets().

        # POINT PHASE
        else:

            # CHANGED: Reset the point ONLY when it is made
            # or when a seven-out occurs.
            if self.roll == old_point or self.roll == 7:
                self.point = None





    
    def check_bets(self, die1: int, die2: int):
        natural = [7, 11]
        craps = [2, 3, 12]
        not_field = [5, 6, 7, 8]

        # CHANGED: Make a copy of the keys so bets can be removed safely.
        for key in list(self.bets.keys()):

            if key == 'Pass Line':
                # CHANGED: Separate come-out and point-phase rules.
                if self.point is None:
                    if self.roll in natural:
                        self.resolve_bets('Pass Line', 'Win')
                    elif self.roll in craps:
                        self.resolve_bets('Pass Line', 'Loss')
                else:
                    if self.roll == self.point:
                        self.resolve_bets('Pass Line', 'Win')
                    elif self.roll == 7:
                        self.resolve_bets('Pass Line', 'Loss')

            elif key == 'Pass Line Odds':
                if self.roll == self.point:
                    self.resolve_bets('Pass Line Odds', 'Win')
                elif self.roll == 7:
                    self.resolve_bets('Pass Line Odds', 'Loss')

            elif key == "Don't Pass":
                # CHANGED: Separate come-out and point-phase rules.
                if self.point is None:
                    if self.roll in natural:
                        self.resolve_bets("Don't Pass", 'Loss')
                    elif self.roll in [2, 3]:
                        self.resolve_bets("Don't Pass", 'Win')
                    elif self.roll == 12:
                        self.resolve_bets("Don't Pass", 'Push')  # CHANGED: Handle push on 12
                else:
                    if self.roll == 7:
                        self.resolve_bets("Don't Pass", 'Win')
                    elif self.roll == self.point:
                        self.resolve_bets("Don't Pass", 'Loss')

            elif key == "Don't Pass Odds":
                # CHANGED: Odds only resolve when a point exists.
                if self.point is not None:
                    if self.roll == 7:
                        self.resolve_bets("Don't Pass Odds", 'Win')
                    elif self.roll == self.point:
                        self.resolve_bets("Don't Pass Odds", 'Loss')

            elif key == 'Come':
            # CHANGED: Handle the Come bet here instead of process_roll().
                if self.come is None:
                    if self.roll in craps:
                        self.resolve_bets('Come', 'Loss')
                        self.come = None  # CHANGED: Reset Come state
                    elif self.roll in natural:
                        self.resolve_bets('Come', 'Win')
                        self.come = None  # CHANGED: Reset Come state
                    else:
                        self.come = self.roll
                else:
                    if self.roll == self.come:
                        self.resolve_bets('Come', 'Win')
                        self.come = None
                    elif self.roll == 7:
                        self.resolve_bets('Come', 'Loss')
                        self.come = None

            elif key == 'Field':
                if self.roll not in not_field:
                    self.resolve_bets('Field', 'Win')
                else:
                    self.resolve_bets('Field', 'Loss')

            elif key == '4':
                if self.roll == 4:
                    self.resolve_bets('4', 'Win')
                elif self.roll == 7:
                    self.resolve_bets('4', 'Loss')

            elif key == '5':
                if self.roll == 5:
                    self.resolve_bets('5', 'Win')
                elif self.roll == 7:
                    self.resolve_bets('5', 'Loss')

            elif key == '6':
                if self.roll == 6:
                    self.resolve_bets('6', 'Win')
                elif self.roll == 7:
                    self.resolve_bets('6', 'Loss')

            elif key == '8':
                if self.roll == 8:
                    self.resolve_bets('8', 'Win')
                elif self.roll == 7:
                    self.resolve_bets('8', 'Loss')

            elif key == '9':
                if self.roll == 9:
                    self.resolve_bets('9', 'Win')
                elif self.roll == 7:
                    self.resolve_bets('9', 'Loss')

            elif key == '10':
                if self.roll == 10:
                    self.resolve_bets('10', 'Win')
                elif self.roll == 7:
                    self.resolve_bets('10', 'Loss')

            elif key == 'Seven':
                if self.roll == 7:
                    self.resolve_bets('Seven', 'Win')
                else:
                    self.resolve_bets('Seven', 'Loss')

            elif key == 'Hard 4':
                if die1 == 1 and die2 == 1:
                    self.resolve_bets('Hard 4', 'Win')
                elif self.roll == 7 or self.roll==4:
                    self.resolve_bets('Hard 4', 'Loss')

            elif key == 'Hard 6':
                if die1 == 2 and die2 == 2:
                    self.resolve_bets('Hard 6', 'Win')
                elif self.roll == 7 or self.roll==6:
                    self.resolve_bets('Hard 6', 'Loss')

            elif key == 'Hard 8':
                if die1 == 3 and die2 == 3:
                    self.resolve_bets('Hard 8', 'Win')
                elif self.roll == 7 or self.roll==8:
                    self.resolve_bets('Hard 8', 'Loss')

            elif key == 'Hard 10':
                if die1 == 4 and die2 == 4:
                    self.resolve_bets('Hard 10', 'Win')
                elif self.roll == 7 or self.roll==10:
                    self.resolve_bets('Hard 10', 'Loss')

            elif key == 'Aces':
                if die1 == 0 and die2 == 0:
                    self.resolve_bets('Aces', 'Win')
                else:
                    self.resolve_bets('Aces', 'Loss')

            elif key =="2+2 (15 for 1)":
                if die1 ==1 and die2 ==0:
                    self.resolve_bets('2+2 (15 for 1)', 'Win')
                else:
                    self.resolve_bets('2+2 (15 for 1)', 'Loss')

            elif key == 'Boxcars':
                if die1 == 5 and die2 == 5:
                    self.resolve_bets('Boxcars', 'Win')
                else:
                    self.resolve_bets('Boxcars', 'Loss')

            elif key == 'Ace Deuce':
                if self.roll == 3:
                    self.resolve_bets('Ace Deuce', 'Win')
                else:
                    self.resolve_bets('Ace Deuce', 'Loss')

            elif key == 'Yo Eleven':
                if self.roll == 11:
                    self.resolve_bets('Yo Eleven', 'Win')
                else:
                    self.resolve_bets('Yo Eleven', 'Loss')

            elif key == "Craps":
                if self.roll in craps:
                    self.resolve_bets('Craps', 'Win')
                else:
                    self.resolve_bets('Craps', 'Loss')

            

    
    def resolve_bets(self, bet, outcome):

        if bet == 'Pass Line':
            total = sum(chip['value'] for chip in self.bets[bet]['chips'])
            if outcome == 'Win':
                self.bankroll += total * 2
                del self.bets[bet]
            elif outcome == 'Loss':
                del self.bets[bet]

        if bet == 'Pass Line Odds':
            total = sum(chip['value'] for chip in self.bets[bet]['chips'])
            if outcome == 'Win':
                if self.roll == 6 or self.roll == 8:
                    self.bankroll += total * 11/5
                if self.roll == 5 or self.roll == 9:
                    self.bankroll += total * 15/6
                if self.roll == 4 or self.roll == 10:
                    self.bankroll += total * 3/1
            del self.bets[bet]

        # ADDED: Don't Pass pays even money
        if bet == "Don't Pass":  # FIXED: Align with other bet conditions
            total = sum(chip['value'] for chip in self.bets[bet]['chips'])
            if outcome == 'Win':
                self.bankroll += total * 2

            # CHANGED: Return the original wager on a push.
            elif outcome == 'Push':
                self.bankroll += total

            del self.bets[bet]  # FIXED: Delete only when resolving Don't Pass


        # ADDED: Don't Pass Odds pay true odds in reverse
        if bet == "Don't Pass Odds":
            total = sum(chip['value'] for chip in self.bets[bet]['chips'])
            if outcome == 'Win':
                if self.point == 6 or self.point == 8:
                    self.bankroll += total * 11/6
                if self.point == 5 or self.point == 9:
                    self.bankroll += total * 5/3
                if self.point == 4 or self.point == 10:
                    self.bankroll += total * 3/2
            del self.bets[bet]

        # ADDED: Come pays even money
        if bet == 'Come':
            total = sum(chip['value'] for chip in self.bets[bet]['chips'])
            if outcome == 'Win':
                self.bankroll += total * 2
            del self.bets[bet]

        # ADDED: Field has different payouts depending on the roll
        if bet == 'Field':
            total = sum(chip['value'] for chip in self.bets[bet]['chips'])
            if outcome == 'Win':
                if self.roll == 2:
                    self.bankroll += total * 3
                elif self.roll == 12:
                    self.bankroll += total * 4
                else:
                    self.bankroll += total * 2
            del self.bets[bet]

        if bet == '4':
            total = sum(chip['value'] for chip in self.bets[bet]['chips'])
            if outcome == 'Win':
                self.bankroll += total * 14/5
            del self.bets[bet]

        if bet == '10':
            total = sum(chip['value'] for chip in self.bets[bet]['chips'])
            if outcome == 'Win':
                self.bankroll += total * 14/5
            del self.bets[bet]

        if bet == '5':
            total = sum(chip['value'] for chip in self.bets[bet]['chips'])
            if outcome == 'Win':
                self.bankroll += total * 12/5
            del self.bets[bet]

        if bet == '9':
            total = sum(chip['value'] for chip in self.bets[bet]['chips'])
            if outcome == 'Win':
                self.bankroll += total * 12/5
            del self.bets[bet]

        if bet == '6':
            total = sum(chip['value'] for chip in self.bets[bet]['chips'])
            if outcome == 'Win':
                self.bankroll += total * 13/6
            del self.bets[bet]

        if bet == '8':
            total = sum(chip['value'] for chip in self.bets[bet]['chips'])
            if outcome == 'Win':
                self.bankroll += total * 13/6
            del self.bets[bet]

        if bet == 'Hard 4':
            total = sum(chip['value'] for chip in self.bets[bet]['chips'])
            if outcome == 'Win':
                self.bankroll += total * 8
            del self.bets[bet]

        if bet == 'Hard 10':
            total = sum(chip['value'] for chip in self.bets[bet]['chips'])
            if outcome == 'Win':
                self.bankroll += total * 8
            del self.bets[bet]

        # FIXED: Hard 5 changed to Hard 6
        if bet == 'Hard 6':
            total = sum(chip['value'] for chip in self.bets[bet]['chips'])
            if outcome == 'Win':
                self.bankroll += total * 10
            del self.bets[bet]

        # FIXED: Hard 9 changed to Hard 8
        if bet == 'Hard 8':
            total = sum(chip['value'] for chip in self.bets[bet]['chips'])
            if outcome == 'Win':
                self.bankroll += total * 10
            del self.bets[bet]

        if bet == 'Aces':
            total = sum(chip['value'] for chip in self.bets[bet]['chips'])
            if outcome == 'Win':
                self.bankroll += total * 31
            del self.bets[bet]

        if bet =='2+2 (15 for 1)':
            total = sum(chip['value'] for chip in self.bets[bet]['chips'])
            if outcome == 'Win':
                self.bankroll += total * 31
            del self.bets[bet] 

        # ADDED: Missing Boxcars bet
        if bet == 'Boxcars':
            total = sum(chip['value'] for chip in self.bets[bet]['chips'])
            if outcome == 'Win':
                self.bankroll += total * 31
            del self.bets[bet]

        # FIXED: Removed extra space after Ace Deuce
        if bet == 'Ace Deuce':
            total = sum(chip['value'] for chip in self.bets[bet]['chips'])
            if outcome == 'Win':
                self.bankroll += total * 16
            del self.bets[bet]

        if bet == 'Yo Eleven':
            total = sum(chip['value'] for chip in self.bets[bet]['chips'])
            if outcome == 'Win':
                self.bankroll += total * 16
            del self.bets[bet]

        # FIXED: Changed Any Craps to Craps
        if bet == 'Craps':
            total = sum(chip['value'] for chip in self.bets[bet]['chips'])
            if outcome == 'Win':
                self.bankroll += total * 8
            del self.bets[bet]

        # ADDED: Missing Seven bet
        if bet == 'Seven':
            total = sum(chip['value'] for chip in self.bets[bet]['chips'])
            if outcome == 'Win':
                self.bankroll += total * 5
            del self.bets[bet]
        

        
        

        

        
# -----------------------------
# START GAME
# -----------------------------
if __name__ == "__main__":
    # Create the game object
    ai = Craps_Game()

    # Start the main game loop
    ai.run_game()
