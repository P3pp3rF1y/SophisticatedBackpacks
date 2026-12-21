package net.p3pp3rf1y.sophisticatedbackpacks.command;

import com.mojang.brigadier.CommandDispatcher;
import com.mojang.brigadier.tree.LiteralCommandNode;
import net.minecraft.commands.CommandPermissionLevels;
import net.minecraft.commands.CommandSourceStack;
import net.minecraft.commands.Commands;
import net.minecraft.commands.arguments.SerializableArgument;
import net.minecraft.core.registries.Registries;
import net.neoforged.bus.api.IEventBus;
import net.neoforged.neoforge.common.NeoForge;
import net.neoforged.neoforge.event.RegisterCommandsEvent;
import net.neoforged.neoforge.registries.DeferredRegister;
import net.p3pp3rf1y.sophisticatedbackpacks.SophisticatedBackpacks;

public class BackpackCommand {
	private static final DeferredRegister<SerializableArgument.Type<?>> COMMAND_ARGUMENT_TYPES = DeferredRegister.create(Registries.COMMAND_ARGUMENT_TYPE,
			SophisticatedBackpacks.MOD_ID);

	private BackpackCommand() {
	}

	public static void init(IEventBus modBus) {
		COMMAND_ARGUMENT_TYPES.register("backpack_uuid", () -> BackpackUUIDArgumentType.TYPE);
		COMMAND_ARGUMENT_TYPES.register("player_name", () -> BackpackPlayerArgumentType.TYPE);
		COMMAND_ARGUMENT_TYPES.register("template_name", () -> BackpackTemplateArgumentType.TYPE);
		COMMAND_ARGUMENT_TYPES.register("backpack_item", () -> BackpackItemArgumentType.TYPE);
		COMMAND_ARGUMENT_TYPES.register("backpack_upgrade_item", () -> BackpackUpgradeItemArgumentType.TYPE);
		COMMAND_ARGUMENT_TYPES.register(modBus);

		NeoForge.EVENT_BUS.addListener(BackpackCommand::registerCommands);
	}

	private static void registerCommands(RegisterCommandsEvent event) {
		CommandDispatcher<CommandSourceStack> dispatcher = event.getDispatcher();
		LiteralCommandNode<CommandSourceStack> mainNode = dispatcher
				.register(Commands.literal("sb").requires(Commands.hasPermission(CommandPermissionLevels.LEVEL_GAMEMASTERS)).then(ListCommand.register())
						.then(GiveCommand.register()).then(RemoveNonPlayerCommand.register()).then(TemplateCommand.register()));
		dispatcher.register(
				Commands.literal("sophisticatedbackpacks").requires(Commands.hasPermission(CommandPermissionLevels.LEVEL_GAMEMASTERS)).redirect(mainNode));
	}
}
