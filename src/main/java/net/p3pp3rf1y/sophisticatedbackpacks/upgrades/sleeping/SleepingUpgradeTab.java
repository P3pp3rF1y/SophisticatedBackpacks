package net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping;

import net.minecraft.ChatFormatting;
import net.minecraft.network.chat.Component;
import net.p3pp3rf1y.sophisticatedbackpacks.SophisticatedBackpacks;
import net.p3pp3rf1y.sophisticatedcore.client.gui.StorageScreenBase;
import net.p3pp3rf1y.sophisticatedcore.client.gui.UpgradeSettingsTab;
import net.p3pp3rf1y.sophisticatedcore.client.gui.controls.ButtonDefinition;
import net.p3pp3rf1y.sophisticatedcore.client.gui.controls.ToggleButton;
import net.p3pp3rf1y.sophisticatedcore.client.gui.utils.Dimension;
import net.p3pp3rf1y.sophisticatedcore.client.gui.utils.Position;
import net.p3pp3rf1y.sophisticatedcore.client.gui.utils.TextureBlitData;
import net.p3pp3rf1y.sophisticatedcore.client.gui.utils.UV;

import static net.p3pp3rf1y.sophisticatedcore.client.gui.controls.ButtonDefinitions.createToggleButtonDefinition;
import static net.p3pp3rf1y.sophisticatedcore.client.gui.controls.ButtonDefinitions.getBooleanStateData;

public class SleepingUpgradeTab extends UpgradeSettingsTab<SleepingUpgradeContainer> {
	private static ToggleButton.StateData state(int column, Component... tooltip) {
		return new ToggleButton.StateData(new TextureBlitData(SophisticatedBackpacks.getIdentifier("textures/gui/sleeping_buttons.png"), new Position(1, 1),
				new Dimension(64, 16), new UV(column * 16, 0), Dimension.SQUARE_16), tooltip);
	}

	private static final Component KEY_TOOLTIP_DETAIL = Component
			.translatable("sleeping.sophisticatedbackpacks.key_detail", Component.translatable("key.sophisticatedbackpacks.inventory_interaction"))
			.withStyle(ChatFormatting.DARK_GRAY, ChatFormatting.ITALIC);
	private static final ButtonDefinition.Toggle<Boolean> ACTION = createToggleButtonDefinition(
			getBooleanStateData(state(1, Component.translatable("sleeping.sophisticatedbackpacks.pick_up")),
					state(0, Component.translatable("sleeping.sophisticatedbackpacks.deploy"))));
	private static final ButtonDefinition.Toggle<Boolean> KEY = createToggleButtonDefinition(
			getBooleanStateData(state(2, Component.translatable("sleeping.sophisticatedbackpacks.key_enabled"), KEY_TOOLTIP_DETAIL),
					state(3, Component.translatable("sleeping.sophisticatedbackpacks.key_disabled"), KEY_TOOLTIP_DETAIL)));
	private final ToggleButton<Boolean> deployPackButton;
	private final ToggleButton<Boolean> keyInteractionButton;

	public SleepingUpgradeTab(SleepingUpgradeContainer container, Position position, StorageScreenBase<?> screen) {
		super(container, position, screen, Component.translatable("item.sophisticatedbackpacks.sleeping_upgrade"),
				Component.translatable("gui.sophisticatedbackpacks.upgrades.sleeping.tooltip"));
		deployPackButton = new ToggleButton<>(new Position(x + 3, y + 24), ACTION, button -> getContainer().performAction(),
				() -> getContainer().getUpgradeWrapper().isDeployed());
		keyInteractionButton = new ToggleButton<>(new Position(x + 23, y + 24), KEY, button -> getContainer().toggleKeyInteraction(),
				() -> getContainer().getUpgradeWrapper().isKeyInteractionEnabled());
		addHideableChild(deployPackButton);
		addHideableChild(keyInteractionButton);
	}

	public ToggleButton<Boolean> getDeployPackButton() {
		return deployPackButton;
	}

	public ToggleButton<Boolean> getKeyInteractionButton() {
		return keyInteractionButton;
	}

	@Override
	protected void moveSlotsToTab() {
		// No item inventory.
	}
}
